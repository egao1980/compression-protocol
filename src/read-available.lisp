(in-package #:compression-protocol)

;;; Reading what a source has ready. A decoder over a socket must not wait
;;; for a full input buffer: a sender that flushes one compressed block and
;;; pauses (a server pushing events) would have the block it already sent
;;; held back until the next one, or the end of the body, filled the buffer.

(defgeneric stream-read-available (source buffer)
  (:documentation
   "Fill BUFFER from index 0 with the octets SOURCE can supply without waiting
    for more than the first: block until one octet is there (or the end of
    SOURCE), then take only what is already available. Return the count, 0
    at the end of SOURCE and only there.

    CL:READ-SEQUENCE waits for the whole buffer, which holds back a flushed
    block until the next one arrives and deadlocks a duplex peer that waits
    for us first. A source with a cheaper bulk read adds a method, and so
    does a decoding stream: it returns what its ready input decodes to, and
    answers CL:LISTEN the same way.

    The method for streams reads a regular file, or a Gray stream with no
    LISTEN method, with READ-SEQUENCE (as before), and any other stream one
    octet at a time while LISTEN is true."))

(defun %regular-file-p (stream)
  "True when STREAM reads a regular file, which never blocks."
  (and (typep stream 'file-stream)
       ;; FILE-LENGTH signals TYPE-ERROR for a socket or pipe fd-stream.
       (handler-case (file-length stream)
         (type-error () nil))
       t))

(defun %listen-supported-p (stream)
  "True unless STREAM is a Gray stream with no STREAM-LISTEN method, where
   CL:LISTEN signals NO-APPLICABLE-METHOD (SBCL defines none for binary ones)."
  (or (not (typep stream 'trivial-gray-streams:fundamental-stream))
      (and (compute-applicable-methods #'trivial-gray-streams:stream-listen
                                       (list stream))
           t)))

(defmethod stream-read-available ((source stream) buffer)
  (let ((end (length buffer)))
    (cond ((zerop end) 0)
          ((or (%regular-file-p source)
               (not (%listen-supported-p source)))
           (read-sequence buffer source))
          (t
           (let ((byte (read-byte source nil nil)))
             (if (null byte)
                 0
                 (let ((n 1))
                   (setf (aref buffer 0) byte)
                   (loop while (and (< n end) (listen source))
                         do (let ((byte (read-byte source nil nil)))
                              (unless byte (loop-finish))
                              (setf (aref buffer n) byte)
                              (incf n)))
                   n)))))))

;;; A Gray binary input stream over INNER: every operation forwards, and
;;; closing it closes INNER. Wrappers add only what they change.

(defclass wrapping-input-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((inner :initarg :inner :reader %wrapped-inner))
  (:documentation "The octets of INNER, read through."))

(defmethod stream-element-type ((s wrapping-input-stream)) '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((s wrapping-input-stream))
  (read-byte (%wrapped-inner s) nil :eof))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s wrapping-input-stream) sequence start end &key)
  (read-sequence sequence (%wrapped-inner s)
                 :start start :end (or end (length sequence))))

(defmethod trivial-gray-streams:stream-listen ((s wrapping-input-stream))
  (octets-ready-p (%wrapped-inner s)))

(defmethod stream-read-available ((s wrapping-input-stream) buffer)
  (stream-read-available (%wrapped-inner s) buffer))

(defmethod close ((s wrapping-input-stream) &key abort)
  (close (%wrapped-inner s) :abort abort)
  (call-next-method))

;;; A BUFFER-PROTOCOL octet input stream reads an octet vector already in
;;; memory: READ-SEQUENCE never waits. Its class is not exported yet
;;; (buffer-protocol#15), so STREAM-READ-AVAILABLE cannot specialize on it;
;;; bounded DECOMPRESS wraps it in this adapter, whose bulk read is one
;;; READ-SEQUENCE instead of a READ-BYTE and a LISTEN per octet. A caller's
;;; stream is not wrapped: its READ-SEQUENCE may wait.

(defclass in-memory-octet-input-stream (wrapping-input-stream)
  ()
  (:documentation "A bulk-readable view of a non-blocking INNER octet stream,
for the octets BOUNDED DECOMPRESS reads from a vector."))

(defmethod stream-read-available ((s in-memory-octet-input-stream) buffer)
  (read-sequence buffer (%wrapped-inner s)))

(defun octets-ready-p (stream)
  "True when an octet of STREAM can be read without waiting: CL:LISTEN, and
   false for a Gray stream that has no LISTEN method. A decoder asks this
   before it pulls more input without waiting."
  (and (%listen-supported-p stream)
       (listen stream)
       t))
