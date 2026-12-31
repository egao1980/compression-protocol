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
    ((streamp data) (buffer-protocol:read-stream-octets data))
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

(defparameter *algorithm-aliases*
  '((:x-gzip . :gzip) (:bz2 . :bzip2) (:zstandard . :zstd) (:brotli . :br)
    (:x-snappy . :snappy))
  "Other names of an algorithm → the name backends specialise on.")

(defun %algorithm (algorithm)
  "ALGORITHM, its alias resolved: what the *-USING-ALGORITHM GFs see."
  (or (cdr (assoc algorithm *algorithm-aliases*)) algorithm))

(defun compress (data &key (algorithm :gzip) level)
  "Compress DATA (octets, string, or stream) with ALGORITHM.
   ALGORITHM is :gzip, :deflate, :zlib, :br, :zstd, or :snappy; aliases
   (:x-gzip, :bz2, :zstandard, :brotli, :x-snappy) resolve before dispatch.
   :bzip2 is decompress-only in the chipz backend."
  (compress-using-algorithm (%algorithm algorithm) data :level level))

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
  (let ((algorithm (%algorithm algorithm)))
    (%call-with-trailing-data
     trailing-data
     (lambda ()
       (if max-output
           (%bounded-decompress data algorithm max-output)
           (decompress-using-algorithm algorithm data))))))

(defun %bounded-decompress (data algorithm max-output)
  (check-type max-output (integer 0))
  (let* ((input (if (streamp data)
                    data
                    (buffer-protocol:make-octet-input-stream (ensure-octets data))))
         (stream (make-decompressing-stream-using-algorithm algorithm input
                                                            :max-output max-output)))
    (handler-case (buffer-protocol:read-stream-octets stream :max max-output
                                                             :initial-size (min (1+ max-output) 65536))
      (buffer-protocol:buffer-limit-exceeded (c)
        (error 'compression-limit-exceeded :algorithm algorithm :limit max-output
                                           :cause c)))))

(defun make-compressing-stream (output &key (algorithm :gzip) level)
  "Return a binary output stream: writes are compressed into OUTPUT."
  (make-compressing-stream-using-algorithm (%algorithm algorithm) output :level level))

;;; MAX-OUTPUT on a stream: a counting wrapper, so every backend honours it.

(defclass limited-input-stream (wrapping-input-stream)
  ((algorithm :initarg :algorithm :reader %limited-algorithm)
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

(defmethod trivial-gray-streams:stream-read-byte ((s limited-input-stream))
  (let ((byte (call-next-method)))
    (unless (eq byte :eof)
      (%count-octets s 1))
    byte))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s limited-input-stream) sequence start end &key)
  (let* ((end (min (or end (length sequence)) (+ start (%limited-room s))))
         (stop (read-sequence sequence (%wrapped-inner s) :start start :end end)))
    (%count-octets s (- stop start))
    stop))

(defmethod stream-read-available ((s limited-input-stream) buffer)
  (let ((room (%limited-room s)))
    (if (<= (length buffer) room)
        (%count-octets s (call-next-method))
        (let* ((part (make-array room :element-type '(unsigned-byte 8)))
               (n (stream-read-available (%wrapped-inner s) part)))
          (replace buffer part :end2 n)
          (%count-octets s n)))))

;;; TRAILING-DATA on a stream: a wrapper whose reads apply the policy, so
;;; it holds for every backend that calls SIGNAL-TRAILING-DATA.

(defclass trailing-data-input-stream (wrapping-input-stream)
  ((policy :initarg :policy :reader %policy))
  (:documentation "The octets of INNER, its TRAILING-DATA-WARNINGs handled by
POLICY (:ERROR or :IGNORE)."))

(defmethod trivial-gray-streams:stream-read-byte :around ((s trailing-data-input-stream))
  (%call-with-trailing-data (%policy s) #'call-next-method))

(defmethod trivial-gray-streams:stream-read-sequence :around
  ((s trailing-data-input-stream) sequence start end &key)
  (declare (ignore sequence start end))
  (%call-with-trailing-data (%policy s) #'call-next-method))

(defmethod trivial-gray-streams:stream-listen :around ((s trailing-data-input-stream))
  (%call-with-trailing-data (%policy s) #'call-next-method))

(defmethod stream-read-available :around ((s trailing-data-input-stream) buffer)
  (declare (ignore buffer))
  (%call-with-trailing-data (%policy s) #'call-next-method))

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
  (let* ((algorithm (%algorithm algorithm))
         (stream (if max-output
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
   (type :initarg :type :reader archive-entry-type :initform nil
         :documentation "What a tar entry is: :FILE, :DIRECTORY, :SYMLINK, :HARDLINK or
:OTHER (FIFO, device, an unknown typeflag). :FILE for ar, NIL for zip entries.")
   (link-name :initarg :link-name :reader archive-entry-link-name :initform nil
              :documentation "The target of a tar :SYMLINK or :HARDLINK entry, else NIL.")
   (method :initarg :method :reader archive-entry-method :initform 0)
   (crc :initarg :crc :reader archive-entry-crc :initform 0)
   (compressed-size :initarg :compressed-size :reader archive-entry-compressed-size :initform 0)
   (uncompressed-size :initarg :uncompressed-size :reader archive-entry-uncompressed-size :initform 0)
   (dos-date :initarg :dos-date :reader archive-entry-dos-date :initform 0)
   (dos-time :initarg :dos-time :reader archive-entry-dos-time :initform 0)
   (mode :initarg :mode :reader archive-entry-mode :initform nil
         :documentation "Permission bits (e.g. #o755) from a tar or ar header, or NIL.")
   (date :initarg :date :initform nil
         :documentation "Universal time of a tar or ar entry's mtime; zip entries keep NIL
and ARCHIVE-ENTRY-DATE decodes their DOS fields.")
   (header-offset :initarg :header-offset :reader archive-entry-header-offset :initform 0)))

(defun archive-entry-p (x) (typep x 'archive-entry))

(defgeneric open-archive (source &key format max-size)
  (:documentation "Open SOURCE (pathname, namestring, octet vector or binary
   stream) as an archive. FORMAT: :zip (default), :tar / :ustar, :tar.gz /
   :tgz, :tar.bz2 / :tbz2 / :tbz or :ar. MAX-SIZE, when given,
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
