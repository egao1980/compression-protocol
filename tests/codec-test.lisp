(in-package #:compression-protocol/tests)

(deftest gzip-roundtrip
  (let* ((raw (encoding-protocol:encode "hello compression"))
         (gz (compress raw :algorithm :gzip))
         (back (decompress gz :algorithm :gzip)))
    (ok (equalp raw back))))

(deftest zlib-roundtrip
  (let* ((raw (encoding-protocol:encode "zlib payload"))
         (z (compress raw :algorithm :zlib)))
    (ok (equalp raw (decompress z :algorithm :zlib)))))

(deftest deflate-roundtrip
  (let* ((raw (encoding-protocol:encode "raw deflate"))
         (d (compress raw :algorithm :deflate)))
    (ok (equalp raw (decompress d :algorithm :deflate)))))

(deftest empty-gzip
  (let ((gz (compress #() :algorithm :gzip)))
    (ok (zerop (length (decompress gz :algorithm :gzip))))))

(deftest unsupported-br
  (ok (signals (compress #(1 2 3) :algorithm :br) 'unsupported-algorithm)))

(deftest string-input
  (ok (string= "hi"
               (encoding-protocol:decode
                (decompress (compress "hi" :algorithm :gzip) :algorithm :gzip)))))

(deftest bounded-decompress
  (let* ((zeros (make-array 1000000 :element-type '(unsigned-byte 8) :initial-element 0))
         (bomb (compress zeros :algorithm :zlib)))
    (ok (< (* 50 (length bomb)) (length zeros)))   ; a bomb: far smaller than its output
    (ok (equalp (decompress bomb :algorithm :zlib :max-output 1000000) zeros))
    (ok (signals (decompress bomb :algorithm :zlib :max-output 999999)
                 'compression-limit-exceeded))
    (ok (= 1000 (handler-case (decompress bomb :algorithm :zlib :max-output 1000)
                  (compression-limit-exceeded (c) (compression-limit-exceeded-limit c)))))
    ;; A stream source works the same way.
    (uiop:with-temporary-file (:stream out :pathname path :element-type '(unsigned-byte 8)
                               :type "z")
      (write-sequence bomb out)
      :close-stream
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (ok (= 1000000 (length (decompress in :algorithm :zlib :max-output 2000000))))))))

;;; compression-protocol#27: every chipz codec decodes through its
;;; decompressing stream (bounded DECOMPRESS, MAKE-DECOMPRESSING-STREAM),
;;; on every Lisp chipz has Gray streams for (ABCL since chipz 0.8.5).
(defparameter *hello-lf-bz2*
  (coerce #(66 90 104 57 49 65 89 38 83 89 193 192 128 226 0 0 1 65 0 0 16 2
            68 160 0 48 205 0 195 70 41 151 23 114 69 56 80 144 193 192 128 226)
          '(simple-array (unsigned-byte 8) (*))))

(defun %encoded (algorithm octets)
  (if (eq algorithm :bzip2)
      *hello-lf-bz2*
      (compress octets :algorithm algorithm)))

(defun %stream-decode (algorithm encoded)
  (uiop:with-temporary-file (:stream out :pathname path :element-type '(unsigned-byte 8))
    (write-sequence encoded out)
    :close-stream
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (let ((stream (make-decompressing-stream in :algorithm algorithm))
            (buffer (make-array 64 :element-type '(unsigned-byte 8))))
        (unwind-protect
             (subseq buffer 0 (read-sequence buffer stream))
          (close stream))))))

(deftest-parametrize every-codec-decodes-through-its-stream
    ((algorithm)
     (:gzip)
     (:zlib)
     (:deflate)
     (:bzip2))
  (let* ((hello (coerce #(104 101 108 108 111 10) '(simple-array (unsigned-byte 8) (*))))
         (encoded (%encoded algorithm hello)))
    (ok (equalp hello (decompress encoded :algorithm algorithm :max-output 6))
        "bounded decompress")
    (ok (signals (decompress encoded :algorithm algorithm :max-output 5)
                 'compression-limit-exceeded)
        "past the limit")
    (ok (equalp hello (%stream-decode algorithm encoded))
        "make-decompressing-stream")))

;;; A backend that allocates up front sees the limit before reading input.
(defvar *seen-max-output* :unset)

(defmethod make-decompressing-stream-using-algorithm
    ((algorithm (eql :test-declared-length)) input &key max-output)
  (setf *seen-max-output* max-output)
  (when (and max-output (> 4294967296 max-output))
    (error 'compression-limit-exceeded :algorithm algorithm :limit max-output))
  input)

(deftest max-output-reaches-backend
  (let ((*seen-max-output* :unset))
    (ok (signals (decompress (make-array 5 :element-type '(unsigned-byte 8))
                             :algorithm :test-declared-length :max-output 1024)
                 'compression-limit-exceeded))
    (ok (eql 1024 *seen-max-output*)))
  (let ((*seen-max-output* :unset))
    (make-decompressing-stream (buffer-protocol:make-octet-input-stream (make-array 0 :element-type '(unsigned-byte 8)))
                               :algorithm :test-declared-length)
    (ok (null *seen-max-output*)))
  ;; Backends whose methods take no keys still accept :max-output.
  (let ((bomb (compress (make-array 100 :element-type '(unsigned-byte 8) :initial-element 0)
                        :algorithm :gzip)))
    (ok (= 100 (length (decompress bomb :algorithm :gzip :max-output 100))))
    (ok (streamp (make-decompressing-stream (buffer-protocol:make-octet-input-stream bomb)
                                            :algorithm :gzip :max-output 100)))))

(deftest corrupt-data-signals-compression-error
  "compression-protocol#7: data chipz cannot decode signals COMPRESSION-ERROR
   (its CAUSE the chipz condition), from DECOMPRESS, the bounded path and a
   decompressing stream alike. zlib and gzip carry a checksum, so damage is
   always found; raw deflate has none, and chipz may return bytes for it."
  (let ((raw (encoding-protocol:encode (format nil "~{~a ~}" (loop for i below 400 collect i)))))
    (flet ((outcome (thunk)
             "NIL when THUNK returns, else the condition's type, or :chipz-cause for a
              COMPRESSION-ERROR caused by a chipz condition."
             (handler-case (progn (funcall thunk) nil)
               (compression-error (e)
                 (if (typep (compression-error-cause e) 'chipz:chipz-error)
                     :chipz-cause
                     (type-of e)))
               (error (e) (type-of e)))))
      (dolist (algorithm '(:deflate :zlib :gzip))
        (let ((bad (copy-seq (compress raw :algorithm algorithm))))
          (fill bad #xff :start (min 12 (1- (length bad))) :end (min 40 (length bad)))
          (dolist (way (list (list "decompress" (lambda () (decompress bad :algorithm algorithm)))
                             (list ":max-output"
                                   (lambda () (decompress bad :algorithm algorithm
                                                              :max-output 100000)))
                             (list "stream"
                                   (lambda ()
                                     (let ((s (make-decompressing-stream
                                               (buffer-protocol:make-octet-input-stream bad)
                                               :algorithm algorithm))
                                           (buf (make-array 4096 :element-type '(unsigned-byte 8))))
                                       (loop while (plusp (read-sequence buf s))))))))
            (destructuring-bind (label thunk) way
              (let ((got (outcome thunk)))
                (ok (if (eq algorithm :deflate)
                        (member got '(nil :chipz-cause))
                        (eq got :chipz-cause))
                    (format nil "~(~a~) ~a: ~s" algorithm label got))))))))))

;;; A raw deflate stream (zlib level 9, one dynamic-Huffman final block) that
;;; ends on its last byte, with nothing after it. zlib and unzip decode it;
;;; chipz before 0.8.1 read past the end and signalled PREMATURE-END-OF-STREAM
;;; (sharplispers/chipz#3); the backend requires 0.8.1. The text is generated.

(defparameter *deflate-ending-on-the-last-byte*
  (concatenate 'string
  "45516db282300cbc4a8e40d3f423c7418cf398a7e24075c6db5b92287f8096ddcdeee624"
  "e38d324c57b96084c7dca6bfc276ac7093717baec205ee4b93586095ada501ce4b4368b3"
  "c46a8c7ea5efc0b0b5f172c9a40a813ae8264ccaa302af659ea466383fd7b1cdcb3df3ef"
  "332618af4dd641991dbb332befa3ba9af92283a0d9a57d983c509f1dd9fdd4f0d343c386"
  "a2d8ec066bfc0118cd0e2b93dc71d2b93438db9a2808a75e93c7a9862983650dcae74121"
  "1c8c4f6a2a9ab710e15fde845a62edc5bd1f82b4dfb1bb2cd542e0b7f15a6199daf8921c"
  "bf4dea306b27b14a61f2f6bd08b4d947c49ed654ba65cd6aceb33bcfbe3d72145a57a91c"
  "02becfa4f352d48c1da609126cd7e71af70dc5a01bee70f78f417f96603d0423e2b11d93"
  "629fcc5670f69e8703173e"))

(defparameter *deflate-ending-on-the-last-byte-text*
  "beam46 clef23 pitch79 clef28 measure97 note37 rest50 dot2 tie38 pitch50
pitch19 staff64 clef14 time94 rest47 voice86 duration69 duration35 alter0
clef47 time89 dot64 pitch74 alter26 clef49 step2 step89 tie81 duration2
alter17 clef60 pitch83 duration92 voice99 tie44 clef15 time40 alter19 clef72
beam14 time85 time70 staff19 tie90 beam91 time44 step32 step13 key42 note82
type24 key92 alter78 step82 measure88 octave63 clef14 staff0 clef59 note25
pitch59 step22 time43 duration83 octave85 voice5 time60 staff68 pitch4
octave27 clef57 duration89 staff5 note53 beam27 type25 slur3 dot31 rest89
measure21 slur71 step31 beam22 duration23 beam9 octave92 beam62 beam10
duration21")

(defun %hex-octets (hex)
  (let ((octets (make-array (floor (length hex) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length octets) octets)
      (setf (aref octets i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(deftest deflate-ending-on-the-last-byte
  (let ((data (%hex-octets *deflate-ending-on-the-last-byte*))
        ;; The text is one line; the literal is wrapped at its spaces.
        (text (encoding-protocol:encode (substitute #\Space #\Newline *deflate-ending-on-the-last-byte-text*))))
    (ok (= 299 (length data)))
    (ok (equalp text (decompress data :algorithm :deflate)) "in memory")
    (ok (equalp text (decompress data :algorithm :deflate :max-output 100000))
        "bounded: through the decompressing stream")
    (ok (equalp data (%hex-octets *deflate-ending-on-the-last-byte*)) "the input is not modified")))

;;; compression-protocol#12: the `_rels/.rels` entry of an XLSX written by
;;; cl-excel (salza2). Raw deflate, one fixed-Huffman final block, so the
;;; end-of-block code is shorter than the longest code. chipz before 0.8.1
;;; signalled PREMATURE-END-OF-STREAM; zlib decodes all 279 octets.

(defparameter *fixed-huffman-rels*
  (concatenate 'string
               "B3B1AFC8CD51284B2D2ACECCCFB35532D433505248CD4BCE4FC9CC4BB7550A0D71D3B550B2B7"
               "E3B2094ACD492C012A29CEC82C285600EAC92BB655CA282929B0D2D72F4ECE48CD4D2CD6CB2F"
               "48CD03CAA4E517E5269600B945E9FA0589C9D989E9A9FA46060666FA45C86628D9A198A9E099"
               "62AB54E49962A8A4105259904A8CD9F9696999C9A92EF9C9A5B9A9792558AC4053013439B128"
               "3DB5C456A92247BF3CBF283B293F3F5B0F68A892BE9D8D3E8A07ED00"))

(defparameter *fixed-huffman-rels-text*
  (format nil "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%~A"
          (concatenate 'string
                       "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">"
                       "<Relationship Id=\"rId1\" Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" Target=\"xl/workbook.xml\"/>"
                       "</Relationships>")))

(deftest deflate-fixed-huffman-final-block
  (let ((data (%hex-octets *fixed-huffman-rels*))
        (text (encoding-protocol:encode *fixed-huffman-rels-text*)))
    (ok (= 180 (length data)))
    (ok (= 279 (length text)))
    (ok (equalp text (decompress data :algorithm :deflate)) "in memory")
    (ok (equalp text (decompress data :algorithm :deflate :max-output 100000))
        "bounded: through the decompressing stream")))

(deftest crc32-check-values
  (flet ((o (s) (map '(vector (unsigned-byte 8)) #'char-code s)))
    (ok (= 0 (compression-protocol:crc32 (o ""))))
    (ok (= #xCBF43926 (compression-protocol:crc32 (o "123456789"))))
    (ok (= #x414FA339 (compression-protocol:crc32
                       (o "The quick brown fox jumps over the lazy dog"))))
    (ok (= #xCBF43926 (compression-protocol:crc32
                       (o "6789") :crc (compression-protocol:crc32 (o "12345")))))
    (ok (= (compression-protocol:crc32 (o "345"))
           (compression-protocol:crc32 (o "123456789") :start 2 :end 5)))))

;;; compression-protocol#60: aliases resolve in the protocol, before dispatch.

(deftest-parametrize aliases-resolve-before-dispatch
    ((alias real) (:x-gzip :gzip) (:bz2 :bzip2))
  (let* ((encoded (if (eq real :bzip2) *hello-lf-bz2* (compress "hello" :algorithm alias)))
         (decoded (decompress encoded :algorithm real)))
    (ok (equalp decoded (decompress encoded :algorithm alias)))
    (ok (equalp decoded (%stream-decode alias encoded)))
    (ok (= 1 (length (compute-applicable-methods #'decompress-using-algorithm
                                                 (list alias encoded))))
        "the backend defines no method for the alias")))

(deftest x-gzip-compresses-as-gzip
  (ok (equalp (compress "abc" :algorithm :gzip) (compress "abc" :algorithm :x-gzip))))
