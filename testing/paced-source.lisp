(defpackage #:compression-protocol/testing
  (:use #:cl)
  (:export #:paced-source
           #:make-paced-source
           #:release-chunk
           #:release-all
           #:would-block
           #:*paced-events*
           #:flushed-chunks
           #:read-available-octets)
  (:documentation "Test helpers for decoders that must stream: a paced
source and sync-flushed fixtures, one compressed block per event."))

(in-package #:compression-protocol/testing)

;;; A paced source hands out one compressed chunk at a time, the way a server
;;; flushes one block per event and then pauses. Reading past the chunks
;;; released so far signals WOULD-BLOCK instead of waiting, so a test fails
;;; the moment a decoder asks for input the sender has not sent yet.

(define-condition would-block (error)
  ((source :initarg :source :reader would-block-source))
  (:report "read past the chunks the paced source has released"))

(defclass paced-source (trivial-gray-streams:fundamental-binary-input-stream)
  ((chunks :initarg :chunks :reader paced-chunks)
   (released :initarg :released :initform 1 :accessor paced-released)
   (chunk :initform 0 :accessor paced-chunk)
   (index :initform 0 :accessor paced-index)))

(defun make-paced-source (chunks &key (released 1))
  "A source of CHUNKS (octet vectors) with the first RELEASED of them sent."
  (make-instance 'paced-source :chunks (coerce chunks 'vector) :released released))

(defun release-chunk (source)
  "Send the next chunk."
  (incf (paced-released source)))

(defun release-all (source)
  (setf (paced-released source) (length (paced-chunks source))))

(defmethod stream-element-type ((s paced-source)) '(unsigned-byte 8))

(defun %ready-p (s)
  (let ((chunks (paced-chunks s)))
    (loop while (and (< (paced-chunk s) (min (paced-released s) (length chunks)))
                     (>= (paced-index s) (length (aref chunks (paced-chunk s)))))
          do (incf (paced-chunk s))
             (setf (paced-index s) 0))
    (< (paced-chunk s) (min (paced-released s) (length chunks)))))

(defun %at-end-p (s)
  (and (not (%ready-p s))
       (>= (paced-released s) (length (paced-chunks s)))))

(defmethod trivial-gray-streams:stream-listen ((s paced-source))
  (%ready-p s))

(defmethod trivial-gray-streams:stream-read-byte ((s paced-source))
  (cond ((%ready-p s)
         (prog1 (aref (aref (paced-chunks s) (paced-chunk s)) (paced-index s))
           (incf (paced-index s))))
        ((%at-end-p s) :eof)
        (t (error 'would-block :source s))))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s paced-source) seq start end &key)
  "CL semantics: fill SEQ or reach the end, so a full read past the released
   chunks signals WOULD-BLOCK."
  (let ((end (or end (length seq))))
    (loop for i from start below end
          do (let ((b (read-byte s nil :eof)))
               (when (eq b :eof) (return i))
               (setf (aref seq i) b))
          finally (return end))))

(defun read-available-octets (stream &key (size 4096))
  "The octets STREAM-READ-AVAILABLE returns into a SIZE buffer."
  (let* ((buffer (make-array size :element-type '(unsigned-byte 8)))
         (n (compression-protocol:stream-read-available stream buffer)))
    (subseq buffer 0 n)))

(defun %octets (list)
  (coerce list '(simple-array (unsigned-byte 8) (*))))

(defparameter *paced-events*
  (mapcar (lambda (s) (%octets (map 'list #'char-code s)))
          (list (format nil "data: {\"n\":1,\"text\":\"hello hello hello\"}~%~%")
                (format nil "data: {\"n\":2,\"text\":\"world world world\"}~%~%")
                (format nil "data: {\"n\":3,\"text\":\"done\"}~%~%")))
  "The three events the fixtures carry, one per flushed block.")

;;; Each event compressed and flushed (Python zlib Z_SYNC_FLUSH, brotli
;;; flush(), zstandard FLUSH_BLOCK), then the finishing chunk.
(defparameter *flushed*
  '(
    (:gzip
     (31 139 8 0 0 0 0 0 0 19 74 73 44 73 180 82 168 86 202 83 178 50 212 81 42 73 173 40 81 178 82 202 72 205 201 201 87 64 34 149 106 185 184 0 0 0 0 255 255)
      (74 65 168 52 130 171 44 207 47 202 73 81 64 34 65 42 1 0 0 0 255 255)
      (66 82 105 12 87 153 146 159 151 10 146 4 0 0 0 255 255)
      (3 0 253 17 207 191 113 0 0 0))
    (:zlib
     (120 156 74 73 44 73 180 82 168 86 202 83 178 50 212 81 42 73 173 40 81 178 82 202 72 205 201 201 87 64 34 149 106 185 184 0 0 0 0 255 255)
      (74 65 168 52 130 171 44 207 47 202 73 81 64 34 65 42 1 0 0 0 255 255)
      (66 82 105 12 87 153 146 159 151 10 146 4 0 0 0 255 255)
      (3 0 253 80 35 78))
    (:deflate
     (74 73 44 73 180 82 168 86 202 83 178 50 212 81 42 73 173 40 81 178 82 202 72 205 201 201 87 64 34 149 106 185 184 0 0 0 0 255 255)
      (74 65 168 52 130 171 44 207 47 202 73 81 64 34 65 42 1 0 0 0 255 255)
      (66 82 105 12 87 153 146 159 151 10 146 4 0 0 0 255 255)
      (3 0))
    (:br
     (139 20 128 100 97 116 97 58 32 123 34 110 34 58 49 44 34 116 101 120 116 34 58 34 104 101 108 108 111 32 104 101 108 108 111 32 104 101 108 108 111 34 125 10 10)
      (72 1 128 95 74 134 12 54 224 0 3 244 98 25 239 0 26 200 65 26 55 116 95 197 0)
      (224 0 128 94 96 3 78 33 212 210 207 7 128 16 37 88 138 253 50 0)
      (3))
    (:zstd
     (40 181 47 253 0 88 44 1 0 248 100 97 116 97 58 32 123 34 110 34 58 49 44 34 116 101 120 116 34 58 34 104 101 108 108 111 32 34 125 10 10 1 0 199 40 99)
      (172 0 0 88 50 119 111 114 108 100 32 34 125 10 10 3 0 41 166 64 185 102 168 32)
      (140 0 0 72 51 100 111 110 101 34 125 10 10 2 0 160 72 51 20 16)
      (1 0 0))
    ))

(defun flushed-chunks (algorithm)
  "Compressed chunks for *PACED-EVENTS*: one flushed block per event, then
   the end. ALGORITHM is :GZIP, :ZLIB, :DEFLATE, :BR or :ZSTD."
  (or (mapcar #'%octets (cdr (assoc algorithm *flushed*)))
      (error "no flushed fixture for ~S" algorithm)))
