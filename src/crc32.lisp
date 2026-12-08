(in-package #:compression-protocol)

;;; CRC-32 (ISO 3309 / IEEE 802.3, reflected), as zip, gzip and zlib.crc32.

(declaim (type (simple-array (unsigned-byte 32) (256)) *crc32-table*))
(defparameter *crc32-table*
  (let ((table (make-array 256 :element-type '(unsigned-byte 32))))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (_ 8)
          (setf c (if (oddp c)
                      (logxor #xedb88320 (ash c -1))
                      (ash c -1))))
        (setf (aref table n) c)))))

(defun %crc32-update (octets start end crc)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets)
           (type fixnum start end)
           (type (unsigned-byte 32) crc)
           (optimize speed))
  (let ((c (logxor crc #xffffffff))
        (table *crc32-table*))
    (declare (type (unsigned-byte 32) c))
    (loop for i of-type fixnum from start below end
          do (setf c (logxor (aref table (logand (logxor c (aref octets i)) #xff))
                             (ash c -8))))
    (logxor c #xffffffff)))

(defun crc32 (octets &key (start 0) end (crc 0))
  "CRC-32 of OCTETS [START, END), as zlib.crc32. CRC continues a running
checksum: (crc32 b :crc (crc32 a)) = (crc32 (concatenate a b))."
  (let* ((octets (if (typep octets '(simple-array (unsigned-byte 8) (*)))
                     octets
                     (coerce octets '(simple-array (unsigned-byte 8) (*)))))
         (end (or end (length octets))))
    (check-type crc (unsigned-byte 32))
    (assert (<= 0 start end (length octets)) (start end)
            "bad bounds [~d, ~d) for ~d octets" start end (length octets))
    (%crc32-update octets start end crc)))
