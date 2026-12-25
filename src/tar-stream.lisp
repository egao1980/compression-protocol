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

(defun %tar-data-cut (off size)
  (%corrupt-tar "entry at ~d has size ~d, past the end of the archive or negative"
                off size))

(defclass tar-entry-input-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((source :initarg :source :reader %tar-entry-source)
   (remaining :initarg :remaining :accessor %tar-entry-remaining)
   (offset :initarg :offset :reader %tar-entry-offset)
   (size :initarg :size :reader %tar-entry-size))
  (:documentation "The data of one tar entry: REMAINING octets of SOURCE, then EOF.
Closing it leaves SOURCE open."))

(defun %tar-entry-cut (s)
  (%tar-data-cut (%tar-entry-offset s) (%tar-entry-size s)))

(defmethod stream-element-type ((s tar-entry-input-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((s tar-entry-input-stream))
  (if (zerop (%tar-entry-remaining s))
      :eof
      (let ((byte (read-byte (%tar-entry-source s) nil nil)))
        (unless byte
          (%tar-entry-cut s))
        (decf (%tar-entry-remaining s))
        byte)))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s tar-entry-input-stream) sequence start end &key)
  (let* ((end (or end (length sequence)))
         (stop (+ start (min (- end start) (%tar-entry-remaining s)))))
    (if (= stop start)
        start
        (let ((got (%read-fully (%tar-entry-source s) sequence start stop)))
          (decf (%tar-entry-remaining s) (- got start))
          (when (< got stop)
            (%tar-entry-cut s))
          got))))

(defmethod trivial-gray-streams:stream-listen ((s tar-entry-input-stream))
  (and (plusp (%tar-entry-remaining s))
       (octets-ready-p (%tar-entry-source s))))

(defmethod stream-read-available ((s tar-entry-input-stream) buffer)
  (let* ((source (%tar-entry-source s))
         (end (min (length buffer) (%tar-entry-remaining s))))
    (cond
      ((zerop end) 0)
      ((= end (length buffer))
       (let ((n (stream-read-available source buffer)))
         (when (zerop n)
           (%tar-entry-cut s))
         (decf (%tar-entry-remaining s) n)
         n))
      (t
       ;; BUFFER is longer than the entry: stop at its end, octet by octet.
       (let ((byte (read-byte source nil nil))
             (n 1))
         (unless byte
           (%tar-entry-cut s))
         (setf (aref buffer 0) byte)
         (loop while (and (< n end) (octets-ready-p source))
               do (let ((byte (read-byte source nil nil)))
                    (unless byte
                      (loop-finish))
                    (setf (aref buffer n) byte)
                    (incf n)))
         (decf (%tar-entry-remaining s) n)
         n)))))

(defun %walk-tar-stream (function in max-size drain)
  "Call FUNCTION on each entry of the tar read from IN, as %OPEN-TAR-ARCHIVE
reads it. DRAIN: read IN to its end after the end of the archive."
  (let ((header (make-array 512 :element-type '(unsigned-byte 8)))
        (scratch nil)
        (off 0)              ; offset of HEADER in the tar
        (pax '())            ; records of a pending pax `x' header
        (long-name nil)      ; name of a pending GNU `L' header
        (long-link nil))     ; link name of a pending GNU `K' header
    (labels ((scratch ()
               (or scratch
                   (setf scratch (make-array 4096 :element-type '(unsigned-byte 8)))))
             (skip (n)
               ;; Octets skipped, N unless IN ends first.
               (let ((buf (scratch))
                     (done 0))
                 (loop while (< done n)
                       do (let* ((want (min (length buf) (- n done)))
                                 (got (%read-fully in buf 0 want)))
                            (incf done got)
                            (when (< got want)
                              (return))))
                 done))
             (skip-data (n size)
               (unless (= (skip n) n)
                 (%tar-data-cut off size)))
             (record (size)
               ;; A metadata record, grown as octets arrive (never SIZE up front).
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
                              (%tar-data-cut off size))
                            (setf fill next)))
                 data)))
      (loop
        (when (or (< (%read-fully in header 0 512) 512)
                  (%zero-block-p header 0))
          (return))
        (multiple-value-bind (kind size entry)
            (%decode-tar-header header off pax long-name long-link nil)
          (ecase kind
            (:pax (setf pax (%parse-pax-records (record size))))
            (:long-name (setf long-name (%tar-long-name (record size) 0 size)))
            (:long-link (setf long-link (%tar-long-name (record size) 0 size)))
            (:ignore (skip-data size size))
            (:entry
             (let ((skip-p (and max-size (> size max-size)
                                (restart-case
                                    (error 'compression-limit-exceeded :algorithm :tar :limit max-size)
                                  (skip-entry ()
                                    :report "Skip this entry and go on with the next."
                                    t)
                                  (continue ()
                                    :report "Hand the entry out anyway."
                                    nil)))))
               (if skip-p
                   (skip-data size size)
                   (let* ((visible (if (archive-entry-directory-p entry) 0 size))
                          (stream (make-instance 'tar-entry-input-stream
                                                 :source in :remaining visible
                                                 :offset off :size size))
                          (left 0))
                     (unwind-protect (funcall function entry stream)
                       ;; The stream is dead after the call: reads give EOF.
                       (setf left (%tar-entry-remaining stream)
                             (%tar-entry-remaining stream) 0))
                     (skip-data (+ left (- size visible)) size))))
             (setf pax '()
                   long-name nil
                   long-link nil)))
          (let ((pad (- (* 512 (ceiling size 512)) size)))
            ;; A source cut inside the padding ends the walk, as OPEN-ARCHIVE.
            (when (< (skip pad) pad)
              (return))
            (incf off (+ 512 size pad)))))
      (when drain
        (loop with buf = (scratch)
              until (zerop (read-sequence buf in)))))
    nil))

(defun %tar-stream-codec (format)
  "The decompression algorithm for a streamable FORMAT, NIL for plain tar."
  (case format
    ((:tar :ustar) nil)
    ((:tar.gz :tgz) :gzip)
    ((:tar.bz2 :tbz2 :tbz) :bzip2)
    ((:zip)
     (error 'archive-error
            :message "cannot stream a zip archive: its central directory is at the end; use OPEN-ARCHIVE"))
    (t
     (error 'archive-error
            :message (format nil "unknown archive format ~s" format)))))

(defun map-archive-stream (function source &key (format :tar) max-size)
  "Call FUNCTION with each entry of the tar in SOURCE, in archive order: an
ARCHIVE-ENTRY and a binary input stream over its data (empty for a
directory), valid only during the call. Octets left unread are skipped.
SOURCE: a binary input stream (read forward only, never closed), a pathname
or namestring (opened and closed here) or an octet vector. FORMAT: :TAR /
:USTAR, :TAR.GZ / :TGZ, :TAR.BZ2 / :TBZ2 / :TBZ. MAX-SIZE: an entry larger
than this signals COMPRESSION-LIMIT-EXCEEDED before FUNCTION sees it, with
restarts SKIP-ENTRY (skip it, go on with the next) and CONTINUE (hand it
out anyway).
Return NIL."
  (check-type max-size (or null (integer 0)))
  (let ((codec (%tar-stream-codec format))
        (function (coerce function 'function)))
    (flet ((walk (raw)
             (if codec
                 (%walk-tar-stream function
                                   (make-decompressing-stream raw :algorithm codec)
                                   max-size t)
                 (%walk-tar-stream function raw max-size nil))))
      (etypecase source
        (stream (walk source))
        ((or pathname string)
         (with-open-file (in source :element-type '(unsigned-byte 8))
           (walk in)))
        (vector
         (walk (make-instance 'in-memory-octet-input-stream
                              :inner (buffer-protocol:make-octet-input-stream
                                      (ensure-octets source)))))))
    nil))

(defmacro do-archive-stream (((entry stream) source &rest keys &key format max-size)
                             &body body)
  "Run BODY with ENTRY and STREAM bound for each entry of the tar in SOURCE:
MAP-ARCHIVE-STREAM with BODY as the function. Return NIL."
  (declare (ignore format max-size))
  `(map-archive-stream (lambda (,entry ,stream) ,@body) ,source ,@keys))
