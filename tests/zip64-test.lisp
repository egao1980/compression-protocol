(in-package #:compression-protocol/tests)

;;; ZIP64 (compression-protocol#20). Sizes past 4 GiB are tested virtually:
;;; *%ZIP64-LIMIT* is lowered, as Python's tests patch zipfile.ZIP64_LIMIT.
;;; Entry counts past 65,535 are real (empty entries).

(defun %sig-count (bytes sig)
  "How many times the 4-byte little-endian signature SIG occurs in BYTES."
  (let ((pat (vector (ldb (byte 8 0) sig) (ldb (byte 8 8) sig)
                     (ldb (byte 8 16) sig) (ldb (byte 8 24) sig))))
    (loop for start = 0 then (1+ at)
          for at = (search pat bytes :start2 start)
          while at count t)))

(defun %eocd-fields (bytes)
  "(count cd-size cd-offset) as the classic EOCD at the end holds them."
  (let ((e (- (length bytes) 22)))
    (list (compression-protocol::%u16 bytes (+ e 10))
          (compression-protocol::%u32 bytes (+ e 12))
          (compression-protocol::%u32 bytes (+ e 16)))))

(defun %entry-texts (archive)
  (mapcar (lambda (e)
            (list (archive-entry-name e)
                  (encoding-protocol:decode (read-entry archive e))))
          (archive-entries archive)))

(deftest zip64-not-written-for-small-archives
  (let ((bytes (write-archive-bytes '(("a.txt" "hello")))))
    (ok (zerop (%sig-count bytes #x06064b50)) "no ZIP64 end record")
    (ok (zerop (%sig-count bytes #x07064b50)) "no ZIP64 locator")
    (ok (= 20 (aref bytes 4)) "version needed 2.0")))

(deftest zip64-forced-roundtrip
  (let* ((entries '(("a.txt" "hello") ("empty" "") ("dir/b.txt" "zip64 body")))
         (bytes (write-archive-bytes entries :zip64 t)))
    (ok (= 1 (%sig-count bytes #x06064b50)) "ZIP64 end record")
    (ok (= 1 (%sig-count bytes #x07064b50)) "ZIP64 locator")
    (ok (equal '(#xffff #xffffffff #xffffffff) (%eocd-fields bytes))
        "classic EOCD holds markers only")
    (ok (= 45 (aref bytes 4)) "version needed 4.5")
    (ok (equal entries (%entry-texts (open-archive bytes :format :zip))))))

(deftest zip64-auto-past-the-limit
  "A 4 GiB crossing, made small: with the limit at 16 bytes, the second and
   third entries' sizes and offsets and the central directory offset need
   ZIP64, the first entry's do not."
  (let* ((entries '(("small.txt" "tiny")
                    ("big.txt" "0123456789abcdefghij0123456789")
                    ("late.txt" "x")))
         (bytes (let ((compression-protocol::*%zip64-limit* 16))
                  (write-archive-bytes entries))))
    (ok (= 1 (%sig-count bytes #x06064b50)) "ZIP64 end record")
    (ok (= 3 (first (%eocd-fields bytes))) "count fits: kept")
    (ok (= #xffffffff (third (%eocd-fields bytes))) "CD offset: marker")
    (ok (= 20 (aref bytes 4)) "small first entry: plain local header")
    (let* ((archive (open-archive bytes :format :zip))
           (es (archive-entries archive)))
      (ok (equal entries (%entry-texts archive)))
      (ok (equal '(4 30 1) (mapcar #'archive-entry-uncompressed-size es)))
      (ok (equal '(0 43 130) (mapcar #'compression-protocol::archive-entry-header-offset es))))))

(deftest zip64-nil-signals-instead-of-truncating
  (let ((compression-protocol::*%zip64-limit* 16))
    (ok (signals (write-archive-bytes '(("big.txt" "0123456789abcdefghij")) :zip64 nil)
                 'archive-error)
        "entry size")
    (ok (signals (write-archive-bytes '(("a" "0123456789") ("b" "0123456789"))
                                      :zip64 nil)
                 'archive-error)
        "entry offset"))
  (ok (signals (compression-protocol::%put-u16
                (make-array 0 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0)
                #x10000)
               'archive-error)
      "a field never masks a value"))

;; 65,535 entries is the marker value itself, so it already needs ZIP64.
(deftest-parametrize zip64-entry-count
    ((count) (#xfffe) (#xffff) (#x10000))
  (let* ((entries (loop for i below count collect (list (format nil "~d" i) "")))
         (bytes (write-archive-bytes entries))
         (archive (open-archive bytes :format :zip))
         (es (archive-entries archive)))
    (ok (= count (length es)))
    (ok (equal (format nil "~d" (1- count)) (archive-entry-name (car (last es)))))
    (ok (zerop (length (read-entry archive (car (last es))))))
    (ok (= (if (>= count #xffff) 1 0) (%sig-count bytes #x06064b50)))
    (if (>= count #xffff)
        (ok (signals (write-archive-bytes entries :zip64 nil) 'archive-error)
            "zip64 nil")
        (ok (= count (first (%eocd-fields bytes)))))))

(deftest zip64-python-fixture
  "tests/fixtures/python-zip64.zip: CPython zipfile with ZIP64_LIMIT = 16, so
   ZIP64 extra fields (sizes, offsets) and end records on small entries,
   one of them deflated."
  (let ((archive (open-archive (%fixture "python-zip64.zip") :format :zip)))
    (ok (equal '("small.txt" "big.txt" "dir/deflated.txt")
               (mapcar #'archive-entry-name (archive-entries archive))))
    (ok (equal "tiny" (encoding-protocol:decode (read-entry archive "small.txt"))))
    (ok (= 60 (length (read-entry archive "big.txt"))))
    (ok (equal (format nil "~{~a~}" (make-list 20 :initial-element "hello zip64 "))
               (encoding-protocol:decode (read-entry archive "dir/deflated.txt"))))))
