(in-package #:compression-protocol/tests)

;;; Zip deflate entries + DOS dates (compression-protocol#23).
;;; tests/fixtures/python-deflate.{zip,sexp}: CPython zipfile writes the
;;; zip and records its own view of it (python_deflate.py gen).

(defun %python-view (stream)
  (let ((*read-eval* nil)
        (*package* (find-package '#:compression-protocol/tests)))
    (read stream)))

(defparameter *python-deflate*
  (with-open-file (s (%fixture "python-deflate.sexp") :external-format :utf-8)
    (%python-view s))
  "zipfile's view of python-deflate.zip: (:name :method :crc :size :date-time :data-hex).")

(defun %unhex (hex)
  (let ((out (make-array (/ (length hex) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length out) out)
      (setf (aref out i) (parse-integer hex :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun %date-time (universal)
  (multiple-value-bind (s mi h d mo y) (decode-universal-time universal 0)
    (list y mo d h mi s)))

(defun %universal (date-time)
  (destructuring-bind (y mo d h mi s) date-time
    (encode-universal-time s mi h d mo y 0)))

(defun %our-view (archive)
  "ARCHIVE seen as zipfile sees it, in the fixture's shape."
  (mapcar (lambda (e)
            (let ((data (read-entry archive e)))
              (list :name (archive-entry-name e)
                    :method (archive-entry-method e)
                    :crc (archive-entry-crc e)
                    :size (archive-entry-uncompressed-size e)
                    :date-time (let ((u (archive-entry-date e))) (and u (%date-time u)))
                    :data-hex (string-downcase
                               (format nil "~{~2,'0x~}" (coerce data 'list))))))
          (archive-entries archive)))

(defun %entries-from-view (view)
  "The fixture's entries as WRITE-ARCHIVE-BYTES input."
  (mapcar (lambda (p)
            (list (getf p :name) (%unhex (getf p :data-hex))
                  :method (ecase (getf p :method) (0 :stored) (8 :deflate))
                  :date (%universal (getf p :date-time))))
          view))

(defun %agree (ours theirs)
  "How many of THEIRS' entries OURS matches field for field."
  (count t (mapcar #'equal ours theirs)))

(deftest zip-deflate-reads-python
  (let* ((archive (open-archive (%fixture "python-deflate.zip") :format :zip))
         (ours (%our-view archive)))
    (ok (= (length *python-deflate*) (%agree ours *python-deflate*))
        (format nil "~d of ~d entries agree with zipfile"
                (%agree ours *python-deflate*) (length *python-deflate*)))))

(deftest zip-deflate-writes-what-python-reads
  "Our writer, given the fixture's entries, yields zipfile's view of them."
  (let* ((bytes (write-archive-bytes (%entries-from-view *python-deflate*)))
         (ours (%our-view (open-archive bytes :format :zip))))
    (ok (= (length *python-deflate*) (%agree ours *python-deflate*))
        (format nil "~d of ~d entries agree" (%agree ours *python-deflate*)
                (length *python-deflate*)))
    (ok (equal '(8 8 8 8 0) (mapcar (lambda (p) (getf p :method)) ours)))))

(deftest zip-deflate-python-zipfile-live
  "CPython zipfile itself reads our output (needs uv on PATH; else skipped)."
  (let ((uv (ignore-errors
             (string-trim '(#\Newline #\Return #\Space)
                          (uiop:run-program '("sh" "-c" "command -v uv")
                                            :output :string)))))
    (if (or (null uv) (zerop (length uv)))
        (skip "uv not on PATH")
        (let ((path (uiop:tmpize-pathname
                     (merge-pathnames "compression-protocol-deflate.zip"
                                      (uiop:temporary-directory)))))
          (unwind-protect
               (progn
                 (with-open-file (s path :direction :output :element-type '(unsigned-byte 8)
                                         :if-exists :supersede)
                   (write-sequence (write-archive-bytes
                                    (%entries-from-view *python-deflate*))
                                   s))
                 (let ((theirs (with-input-from-string
                                   (s (uiop:run-program
                                       (list uv "run" "--no-project" "python" "-I"
                                             (namestring (%fixture "python_deflate.py"))
                                             "dump" (namestring path))
                                       :output :string :external-format :utf-8))
                                 (%python-view s))))
                   (ok (= (length *python-deflate*) (%agree theirs *python-deflate*))
                       (format nil "zipfile: ~d of ~d entries agree"
                               (%agree theirs *python-deflate*)
                               (length *python-deflate*)))))
            (uiop:delete-file-if-exists path))))))

(deftest zip-deflate-archive-wide-and-per-entry
  (let* ((text (format nil "~{~a~}" (make-list 200 :initial-element "repeat ")))
         (bytes (write-archive-bytes `(("d.txt" ,text) ("s.txt" ,text :method :stored))
                                     :method :deflate))
         (archive (open-archive bytes :format :zip))
         (es (archive-entries archive)))
    (ok (equal '(8 0) (mapcar #'archive-entry-method es)))
    (ok (< (archive-entry-compressed-size (first es)) 100) "deflated")
    (ok (= (length text) (archive-entry-compressed-size (second es))) "stored")
    (ok (every (lambda (e) (string= text (encoding-protocol:decode (read-entry archive e))))
               es))))

(deftest zip-default-date-is-1980
  (let* ((archive (open-archive (write-archive-bytes '(("a" "x"))) :format :zip))
         (e (first (archive-entries archive))))
    (ok (= (+ (ash 0 9) (ash 1 5) 1) (archive-entry-dos-date e)) "1980-01-01")
    (ok (zerop (archive-entry-dos-time e)) "00:00:00")
    (ok (equal '(1980 1 1 0 0 0) (%date-time (archive-entry-date e))))))

(deftest-parametrize zip-date-rounding-and-range
    ((date-time expected)
     ('(2024 5 17 13 45 31) '(2024 5 17 13 45 30))
     ('(2107 12 31 23 59 59) '(2107 12 31 23 59 58))
     ('(1979 12 31 23 59 59) :error)
     ('(2108 1 1 0 0 0) :error))
  (let ((entries `(("a" "x" :date ,(%universal date-time)))))
    (if (eq expected :error)
        (ok (signals (write-archive-bytes entries) 'archive-error))
        (ok (equal expected
                   (%date-time (archive-entry-date
                                (first (archive-entries
                                        (open-archive (write-archive-bytes entries)
                                                      :format :zip))))))))))

(deftest zip-bad-method-signals
  (ok (signals (write-archive-bytes '(("a" "x" :method :bzip2))) 'archive-error)))

(deftest zip-deflate-zip64
  "Deflated entries past a (lowered) ZIP64 limit round-trip."
  (let* ((text (format nil "~{~a~}" (make-list 40 :initial-element "zip64 deflate ")))
         (entries `(("a.txt" ,text) ("b.txt" ,text)))
         (bytes (let ((compression-protocol::*%zip64-limit* 40))
                  (write-archive-bytes entries :method :deflate)))
         (archive (open-archive bytes :format :zip)))
    (ok (= 1 (%sig-count bytes #x06064b50)) "ZIP64 end record")
    (ok (equal (list text text)
               (mapcar (lambda (e) (encoding-protocol:decode (read-entry archive e)))
                       (archive-entries archive))))))
