(in-package #:compression-protocol)

(defvar *compression-backend* :chipz
  "Hint for which codec implementation is loaded. Methods live on ALGORITHM.")

(defun ensure-octets (data)
  "DATA as a simple octet vector: an octet vector (copied unless it is
already simple), a string (UTF-8), or a binary stream (read to its end).
Anything else signals COMPRESSION-ERROR. Backends coerce their input with it."
  (cond
    ((and (vectorp data) (not (stringp data)))
     (coerce data '(simple-array (unsigned-byte 8) (*))))
    ((stringp data) (encoding-protocol:encode data))
    ((streamp data)
     (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0))
           (buf (make-array 4096 :element-type '(unsigned-byte 8))))
       (loop for n = (read-sequence buf data)
             while (plusp n)
             do (loop for i below n do (vector-push-extend (aref buf i) out)))
       (coerce out '(simple-array (unsigned-byte 8) (*)))))
    (t (error 'compression-error
              :message (format nil "not octets, string, or stream: ~s" (type-of data))))))

(defgeneric compress-using-algorithm (algorithm data &key level)
  (:documentation "Backend GF. Specialize ALGORITHM with EQL. Do not specialize COMPRESS."))

(defgeneric decompress-using-algorithm (algorithm data &key)
  (:documentation "Backend GF. Specialize ALGORITHM with EQL. Do not specialize DECOMPRESS."))

(defgeneric make-compressing-stream-using-algorithm (algorithm output &key level)
  (:documentation "Backend GF. Push compressed bytes into OUTPUT."))

(defgeneric make-decompressing-stream-using-algorithm (algorithm input &key)
  (:documentation "Backend GF. Pull decompressed bytes from INPUT.
:MAX-OUTPUT, when given, is the caller's output limit. A backend that must
allocate up front (e.g. from a declared length) checks it first and signals
COMPRESSION-LIMIT-EXCEEDED; an incremental backend may ignore it, since
MAKE-DECOMPRESSING-STREAM counts the octets read and enforces the limit
itself. Every call accepts the key, since the default method names it."))

(defmethod compress-using-algorithm (algorithm data &key level)
  (declare (ignore data level))
  (error 'unsupported-algorithm
         :algorithm algorithm
         :message (format nil "no compression backend for ~s" algorithm)))

(defmethod decompress-using-algorithm (algorithm data &key)
  (declare (ignore data))
  (error 'unsupported-algorithm
         :algorithm algorithm
         :message (format nil "no decompression backend for ~s" algorithm)))

(defmethod make-compressing-stream-using-algorithm (algorithm output &key level)
  (declare (ignore output level))
  (error 'unsupported-algorithm
         :algorithm algorithm
         :message (format nil "no compressing stream for ~s" algorithm)))

(defmethod make-decompressing-stream-using-algorithm (algorithm input &key max-output)
  (declare (ignore input max-output))
  (error 'unsupported-algorithm
         :algorithm algorithm
         :message (format nil "no decompressing stream for ~s" algorithm)))

(defun compress (data &key (algorithm :gzip) level)
  "Compress DATA (octets, string, or stream) with ALGORITHM.
   ALGORITHM is :gzip, :deflate, :zlib, :br, :zstd, or :snappy.
   :bzip2 / :bz2 are decompress-only in the chipz backend."
  (compress-using-algorithm algorithm data :level level))

(defun %call-with-trailing-data (policy thunk)
  "THUNK's values, with POLICY (:WARN, :ERROR or :IGNORE) applied to the
TRAILING-DATA-WARNINGs it signals."
  (check-type policy (member :warn :error :ignore))
  (if (eq policy :warn)
      (funcall thunk)
      (handler-bind ((trailing-data-warning
                       (lambda (c)
                         (if (eq policy :ignore)
                             (muffle-warning c)
                             (error 'trailing-data-error
                                    :algorithm (trailing-data-algorithm c)
                                    :offset (trailing-data-offset c)
                                    :octets (trailing-data-count c)
                                    :cause c)))))
        (funcall thunk))))

(defun decompress (data &key (algorithm :gzip) max-output (trailing-data :warn))
  "Decompress DATA (octets or stream) with ALGORITHM.
With MAX-OUTPUT, read through the backend's decompressing stream and stop
past MAX-OUTPUT bytes, signalling COMPRESSION-LIMIT-EXCEEDED. A
decompression bomb then never allocates more than MAX-OUTPUT + 1 bytes.
TRAILING-DATA: what octets after the last stream that do not start another
one do (see TRAILING-DATA). :WARN (default): a TRAILING-DATA-WARNING, then
the decoded data unless a handler transfers control; :ERROR: a
TRAILING-DATA-ERROR; :IGNORE: the decoded data, no condition."
  (%call-with-trailing-data
   trailing-data
   (lambda ()
     (if max-output
         (%bounded-decompress data algorithm max-output)
         (decompress-using-algorithm algorithm data)))))

(defun %bounded-decompress (data algorithm max-output)
  (check-type max-output (integer 0))
  (let* ((input (if (streamp data)
                    data
                    (make-instance 'in-memory-octet-input-stream
                                   :inner (buffer-protocol:make-octet-input-stream (ensure-octets data)))))
         (stream (make-decompressing-stream-using-algorithm algorithm input
                                                            :max-output max-output))
         (out (make-array (min max-output 65536) :element-type '(unsigned-byte 8)
                                                 :adjustable t :fill-pointer 0))
         (buf (make-array 8192 :element-type '(unsigned-byte 8))))
    (loop for n = (read-sequence buf stream)
          while (plusp n)
          do (let ((length (length out)))
               (when (> (+ length n) max-output)
                 (error 'compression-limit-exceeded :algorithm algorithm :limit max-output))
               (when (> (+ length n) (array-dimension out 0))
                 (setf out (adjust-array out (max (+ length n) (* 2 (array-dimension out 0))))))
               (setf (fill-pointer out) (+ length n))
               (replace out buf :start1 length :end2 n)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun make-compressing-stream (output &key (algorithm :gzip) level)
  "Return a binary output stream: writes are compressed into OUTPUT."
  (make-compressing-stream-using-algorithm algorithm output :level level))

;;; MAX-OUTPUT on a stream: a counting wrapper, so every backend honours it.

(defclass limited-input-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((inner :initarg :inner :reader %limited-inner)
   (algorithm :initarg :algorithm :reader %limited-algorithm)
   (limit :initarg :limit :reader %limited-limit)
   (count :initform 0 :accessor %limited-count))
  (:documentation "The octets of INNER, at most LIMIT of them: reading one
more signals COMPRESSION-LIMIT-EXCEEDED."))

(defun %count-octets (stream n)
  "Count N more octets read from STREAM, a LIMITED-INPUT-STREAM; past its
limit, signal COMPRESSION-LIMIT-EXCEEDED. Return N."
  (when (> (incf (%limited-count stream) n) (%limited-limit stream))
    (error 'compression-limit-exceeded
           :algorithm (%limited-algorithm stream)
           :limit (%limited-limit stream)))
  n)

(defun %limited-room (stream)
  "Octets STREAM may still read, plus the one that proves a bomb."
  (1+ (- (%limited-limit stream) (%limited-count stream))))

(defmethod stream-element-type ((s limited-input-stream)) '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((s limited-input-stream))
  (let ((byte (read-byte (%limited-inner s) nil :eof)))
    (unless (eq byte :eof)
      (%count-octets s 1))
    byte))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s limited-input-stream) sequence start end &key)
  (let* ((end (min (or end (length sequence)) (+ start (%limited-room s))))
         (stop (read-sequence sequence (%limited-inner s) :start start :end end)))
    (%count-octets s (- stop start))
    stop))

(defmethod trivial-gray-streams:stream-listen ((s limited-input-stream))
  (octets-ready-p (%limited-inner s)))

(defmethod stream-read-available ((s limited-input-stream) buffer)
  (let ((room (%limited-room s)))
    (if (<= (length buffer) room)
        (%count-octets s (stream-read-available (%limited-inner s) buffer))
        (let* ((part (make-array room :element-type '(unsigned-byte 8)))
               (n (stream-read-available (%limited-inner s) part)))
          (replace buffer part :end2 n)
          (%count-octets s n)))))

(defmethod close ((s limited-input-stream) &key abort)
  (close (%limited-inner s) :abort abort)
  (call-next-method))

;;; TRAILING-DATA on a stream: a wrapper whose reads apply the policy, so
;;; it holds for every backend that calls SIGNAL-TRAILING-DATA.

(defclass trailing-data-input-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((inner :initarg :inner :reader %policy-inner)
   (policy :initarg :policy :reader %policy))
  (:documentation "The octets of INNER, its TRAILING-DATA-WARNINGs handled by
POLICY (:ERROR or :IGNORE)."))

(defmacro %with-stream-policy ((stream) &body body)
  `(%call-with-trailing-data (%policy ,stream) (lambda () ,@body)))

(defmethod stream-element-type ((s trailing-data-input-stream)) '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((s trailing-data-input-stream))
  (%with-stream-policy (s)
                       (read-byte (%policy-inner s) nil :eof)))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s trailing-data-input-stream) sequence start end &key)
  (%with-stream-policy (s)
                       (read-sequence sequence (%policy-inner s) :start start :end (or end (length sequence)))))

(defmethod trivial-gray-streams:stream-listen ((s trailing-data-input-stream))
  (%with-stream-policy (s)
                       (octets-ready-p (%policy-inner s))))

(defmethod stream-read-available ((s trailing-data-input-stream) buffer)
  (%with-stream-policy (s)
                       (stream-read-available (%policy-inner s) buffer)))

(defmethod close ((s trailing-data-input-stream) &key abort)
  (close (%policy-inner s) :abort abort)
  (call-next-method))

(defun make-decompressing-stream (input &key (algorithm :gzip) max-output
                                          (trailing-data :warn))
  "Return a binary input stream of decompressed bytes from INPUT.
MAX-OUTPUT, when given, bounds the decompressed size: reading the octet past
MAX-OUTPUT signals COMPRESSION-LIMIT-EXCEEDED, whatever the backend. The
backend sees it too (see MAKE-DECOMPRESSING-STREAM-USING-ALGORITHM).
TRAILING-DATA (:WARN, :ERROR or :IGNORE) as for DECOMPRESS, applied by the
read that reaches the trailing data."
  (check-type trailing-data (member :warn :error :ignore))
  (when max-output
    (check-type max-output (integer 0)))
  (let ((stream (if max-output
                    (make-decompressing-stream-using-algorithm algorithm input
                                                               :max-output max-output)
                    (make-decompressing-stream-using-algorithm algorithm input))))
    (unless (eq trailing-data :warn)
      (setf stream (make-instance 'trailing-data-input-stream
                                  :inner stream :policy trailing-data)))
    (if max-output
        (make-instance 'limited-input-stream
                       :inner stream :algorithm algorithm :limit max-output)
        stream)))

(defclass archive ()
  ((format :initarg :format :reader archive-format)
   (closed :initform nil :accessor archive-closed-p)))

(defclass archive-entry ()
  ((name :initarg :name :reader archive-entry-name)
   (directory-p :initarg :directory-p :reader archive-entry-directory-p :initform nil)
   (method :initarg :method :reader archive-entry-method :initform 0)
   (crc :initarg :crc :reader archive-entry-crc :initform 0)
   (compressed-size :initarg :compressed-size :reader archive-entry-compressed-size :initform 0)
   (uncompressed-size :initarg :uncompressed-size :reader archive-entry-uncompressed-size :initform 0)
   (dos-date :initarg :dos-date :reader archive-entry-dos-date :initform 0)
   (dos-time :initarg :dos-time :reader archive-entry-dos-time :initform 0)
   (mode :initarg :mode :reader archive-entry-mode :initform nil
         :documentation "Permission bits (e.g. #o755) from a tar header, or NIL.")
   (date :initarg :date :initform nil
         :documentation "Universal time of a tar entry's mtime; zip entries keep NIL and
ARCHIVE-ENTRY-DATE decodes their DOS fields.")
   (header-offset :initarg :header-offset :reader archive-entry-header-offset :initform 0)))

(defun archive-entry-p (x) (typep x 'archive-entry))

(defgeneric open-archive (source &key format max-size)
  (:documentation "Open SOURCE (pathname, namestring, octet vector or binary
   stream) as an archive. FORMAT defaults to :zip. MAX-SIZE, when given,
   bounds the inflated size of a :tar.gz or :tar.bz2 archive: past it,
   COMPRESSION-LIMIT-EXCEEDED, without inflating more than MAX-SIZE + 1
   bytes. Other formats are read as they are and ignore it; bound their
   entries with READ-ENTRY's MAX-SIZE."))

(defgeneric close-archive (archive)
  (:documentation "Release archive resources. Idempotent."))

(defgeneric archive-entries (archive)
  (:documentation "List of ARCHIVE-ENTRY objects."))

(defgeneric read-entry (archive entry &key max-size)
  (:documentation "Return uncompressed octets for ENTRY (an ARCHIVE-ENTRY or name string).
A damaged archive or entry signals ARCHIVE-ERROR (a zip entry whose size or
CRC-32 does not match its header offers CONTINUE, which returns the bytes
anyway); data the codec cannot decode signals COMPRESSION-ERROR. MAX-SIZE,
when given, bounds the entry's uncompressed size: past it,
COMPRESSION-LIMIT-EXCEEDED, without inflating more than MAX-SIZE + 1
bytes."))

(defgeneric write-entry (archive name data &key)
  (:documentation "Append NAME → DATA to a writable archive. Optional for read-only formats."))

(defmethod close-archive ((archive archive))
  (setf (archive-closed-p archive) t)
  archive)

(defmethod write-entry (archive name data &key)
  (declare (ignore name data))
  (error 'archive-error
         :message (format nil "write-entry not supported for ~s" (archive-format archive))))
