(in-package #:compression-protocol)

;;; Walking a tar sequentially (#48): headers go through %DECODE-TAR-HEADER
;;; (shared with %OPEN-TAR-ARCHIVE); data is copied through fixed buffers.

(defun %read-fully (stream sequence start end)
  "Read SEQUENCE[START, END) from STREAM until full or the end of STREAM.
Return the index after the last element stored."
  (let ((pos start))
    (loop while (< pos end)
          do (let ((next (read-sequence sequence stream :start pos :end end)))
               (when (= next pos)
                 (return))
               (setf pos next)))
    pos))

(defun %data-cut (format off size)
  (%corrupt-archive format "entry at ~d has size ~d, past the end of the archive or negative"
                    off size))

(defclass archive-entry-input-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((source :initarg :source :reader %entry-source)
   (remaining :initarg :remaining :accessor %entry-remaining)
   (format :initarg :format :reader %entry-format)
   (offset :initarg :offset :reader %entry-offset)
   (size :initarg :size :reader %entry-size))
  (:documentation "The data of one tar or ar entry: REMAINING octets of SOURCE,
then EOF. Closing it leaves SOURCE open."))

(defun %entry-cut (s)
  (%data-cut (%entry-format s) (%entry-offset s) (%entry-size s)))

(defmethod stream-element-type ((s archive-entry-input-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((s archive-entry-input-stream))
  (if (zerop (%entry-remaining s))
      :eof
      (let ((byte (read-byte (%entry-source s) nil nil)))
        (unless byte
          (%entry-cut s))
        (decf (%entry-remaining s))
        byte)))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s archive-entry-input-stream) sequence start end &key)
  (let* ((end (or end (length sequence)))
         (stop (+ start (min (- end start) (%entry-remaining s)))))
    (if (= stop start)
        start
        (let ((got (%read-fully (%entry-source s) sequence start stop)))
          (decf (%entry-remaining s) (- got start))
          (when (< got stop)
            (%entry-cut s))
          got))))

(defmethod trivial-gray-streams:stream-listen ((s archive-entry-input-stream))
  (and (plusp (%entry-remaining s))
       (octets-ready-p (%entry-source s))))

(defmethod stream-read-available ((s archive-entry-input-stream) buffer)
  (let* ((source (%entry-source s))
         (end (min (length buffer) (%entry-remaining s))))
    (cond
      ((zerop end) 0)
      ((= end (length buffer))
       (let ((n (stream-read-available source buffer)))
         (when (zerop n)
           (%entry-cut s))
         (decf (%entry-remaining s) n)
         n))
      (t
       ;; BUFFER is longer than the entry: stop at its end, octet by octet.
       (let ((byte (read-byte source nil nil))
             (n 1))
         (unless byte
           (%entry-cut s))
         (setf (aref buffer 0) byte)
         (loop while (and (< n end) (octets-ready-p source))
               do (let ((byte (read-byte source nil nil)))
                    (unless byte
                      (loop-finish))
                    (setf (aref buffer n) byte)
                    (incf n)))
         (decf (%entry-remaining s) n)
         n)))))

;;; What the tar and ar walkers share. BUFFER is scratch space.

(defun %skip-octets (in n buffer)
  "Read N octets of IN away. Return how many there were, N unless IN ends."
  (let ((done 0))
    (loop while (< done n)
          do (let* ((want (min (length buffer) (- n done)))
                    (got (%read-fully in buffer 0 want)))
               (incf done got)
               (when (< got want)
                 (return))))
    done))

(defun %skip-data (in n buffer format off size)
  "Skip N octets of the entry at OFF, which must be there."
  (unless (= (%skip-octets in n buffer) n)
    (%data-cut format off size)))

(defun %read-record (in size format off)
  "A metadata record of SIZE octets, grown as they arrive (never SIZE up front)."
  (let ((data (make-array (min size 4096) :element-type '(unsigned-byte 8)))
        (fill 0))
    (loop while (< fill size)
          do (when (= fill (length data))
               (let ((new (make-array (min size (* 2 (length data)))
                                      :element-type '(unsigned-byte 8))))
                 (replace new data)
                 (setf data new)))
             (let ((next (%read-fully in data fill (length data))))
               (when (< next (length data))
                 (%data-cut format off size))
               (setf fill next)))
    data))

(defun %hand-out-entry (function entry in buffer format off max-size)
  "Call FUNCTION on ENTRY, whose header is at OFF, and a stream over its data;
then skip what it left unread. IN is at the data, and after it on return."
  (let* ((size (archive-entry-uncompressed-size entry))
         (skip-p (and max-size (> size max-size)
                      (restart-case
                          (error 'compression-limit-exceeded :algorithm format :limit max-size)
                        (skip-entry ()
                          :report "Skip this entry and go on with the next."
                          t)
                        (continue ()
                          :report "Hand the entry out anyway."
                          nil)))))
    (if skip-p
        (%skip-data in size buffer format off size)
        (let* ((visible (if (archive-entry-directory-p entry) 0 size))
               (stream (make-instance 'archive-entry-input-stream
                                      :source in :remaining visible
                                      :format format :offset off :size size))
               (left 0))
          (unwind-protect (funcall function entry stream)
            ;; The stream is dead after the call: reads give EOF.
            (setf left (%entry-remaining stream)
                  (%entry-remaining stream) 0))
          (%skip-data in (+ left (- size visible)) buffer format off size)))))

(defun %walk-tar-stream (function in max-size drain)
  "Call FUNCTION on each entry of the tar read from IN, as %OPEN-TAR-ARCHIVE
reads it. DRAIN: read IN to its end after the end of the archive."
  (let ((header (make-array 512 :element-type '(unsigned-byte 8)))
        (buffer (make-array 4096 :element-type '(unsigned-byte 8)))
        (off 0)              ; offset of HEADER in the tar
        (pax '())            ; records of a pending pax `x' header
        (long-name nil)      ; name of a pending GNU `L' header
        (long-link nil))     ; link name of a pending GNU `K' header
    (loop
      (when (or (< (%read-fully in header 0 512) 512)
                (%zero-block-p header 0))
        (return))
      (multiple-value-bind (kind size entry)
          (%decode-tar-header header off pax long-name long-link nil)
        (flet ((record () (%read-record in size :tar off)))
          (ecase kind
            (:pax (setf pax (%parse-pax-records (record))))
            (:long-name (setf long-name (%tar-long-name (record) 0 size)))
            (:long-link (setf long-link (%tar-long-name (record) 0 size)))
            (:ignore (%skip-data in size buffer :tar off size))
            (:entry
             (%hand-out-entry function entry in buffer :tar off max-size)
             (setf pax '()
                   long-name nil
                   long-link nil))))
        (let ((pad (- (* 512 (ceiling size 512)) size)))
          ;; A source cut inside the padding ends the walk, as OPEN-ARCHIVE.
          (when (< (%skip-octets in pad buffer) pad)
            (return))
          (incf off (+ 512 size pad)))))
    (when drain
      (loop until (zerop (read-sequence buffer in))))
    nil))

(defun %archive-stream-codec (format)
  "The decompression algorithm for a streamable FORMAT, NIL for plain tar and ar."
  (case format
    ((:tar :ustar :ar) nil)
    ((:tar.gz :tgz) :gzip)
    ((:tar.bz2 :tbz2 :tbz) :bzip2)
    ((:zip)
     (error 'archive-error
            :message "cannot stream a zip archive: its central directory is at the end; use OPEN-ARCHIVE"))
    (t
     (error 'archive-error
            :message (format nil "unknown archive format ~s" format)))))

(defun map-archive-stream (function source &key (format :tar) max-size)
  "Call FUNCTION with each entry of the tar or ar in SOURCE, in archive order:
an ARCHIVE-ENTRY and a binary input stream over its data (empty for a
directory), valid only during the call. Octets left unread are skipped.
SOURCE: a binary input stream (read forward only, never closed), a pathname
or namestring (opened and closed here) or an octet vector. FORMAT: :TAR /
:USTAR, :TAR.GZ / :TGZ, :TAR.BZ2 / :TBZ2 / :TBZ, :AR. MAX-SIZE: an entry
larger than this signals COMPRESSION-LIMIT-EXCEEDED before FUNCTION sees it,
with restarts SKIP-ENTRY (skip it, go on with the next) and CONTINUE (hand it
out anyway).
Return NIL."
  (check-type max-size (or null (integer 0)))
  (let ((codec (%archive-stream-codec format))
        (function (coerce function 'function)))
    (flet ((walk (raw)
             (cond
               ((eq format :ar) (%walk-ar-stream function raw max-size))
               (codec (%walk-tar-stream function
                                        (make-decompressing-stream raw :algorithm codec)
                                        max-size t))
               (t (%walk-tar-stream function raw max-size nil)))))
      (etypecase source
        (stream (walk source))
        ((or pathname string)
         (with-open-file (in source :element-type '(unsigned-byte 8))
           (walk in)))
        (vector
         (walk (buffer-protocol:make-octet-input-stream (ensure-octets source))))))
    nil))

(defmacro do-archive-stream (((entry stream) source &rest keys &key format max-size)
                             &body body)
  "Run BODY with ENTRY and STREAM bound for each entry of the tar or ar in
SOURCE: MAP-ARCHIVE-STREAM with BODY as the function. Return NIL."
  (declare (ignore format max-size))
  `(map-archive-stream (lambda (,entry ,stream) ,@body) ,source ,@keys))
