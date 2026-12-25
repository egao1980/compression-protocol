(in-package #:compression-protocol/tests)

(deftest tar-stored-roundtrip
  (let* ((bytes (write-archive-bytes
                 '(("countries/DE.sexp" "(:code \"DE\")")
                   ("empty.txt" ""))
                 :format :tar))
         (archive (open-archive bytes :format :tar))
         (names (mapcar #'archive-entry-name (archive-entries archive))))
    (ok (member "countries/DE.sexp" names :test #'string=))
    (ok (member "empty.txt" names :test #'string=))
    (ok (string= "(:code \"DE\")"
                 (encoding-protocol:decode (read-entry archive "countries/DE.sexp"))))
    (ok (zerop (length (read-entry archive "empty.txt"))))
    (close-archive archive)))

(deftest tar-gz-roundtrip
  (let* ((bytes (write-archive-bytes '(("a.txt" "hello tar")) :format :tar.gz))
         (archive (open-archive bytes :format :tgz)))
    (ok (string= "hello tar"
                 (encoding-protocol:decode (read-entry archive "a.txt"))))
    (close-archive archive)))

(defparameter *hello-bz2*
  (coerce #(66 90 104 57 49 65 89 38 83 89 193 192 128 226 0 0 1 65 0 0 16 2
            68 160 0 48 205 0 195 70 41 151 23 114 69 56 80 144 193 192 128 226)
          '(simple-array (unsigned-byte 8) (*))))

(defparameter *hello-lf*
  (coerce #(104 101 108 108 111 10) '(simple-array (unsigned-byte 8) (*))))

(deftest bzip2-decompress
  ;; Octets, not a source-file newline — Windows checkout is CRLF.
  (ok (equalp *hello-lf* (decompress *hello-bz2* :algorithm :bzip2)))
  (ok (equalp *hello-lf* (decompress *hello-bz2* :algorithm :bz2)))
  (ok (signals (compress "x" :algorithm :bzip2) 'unsupported-algorithm)))

(deftest bzip2-corrupt-signals-compression-error
  "compression-protocol#7, #8: damaged bzip2 data signals COMPRESSION-ERROR
   with chipz's condition as its CAUSE: truncated, and each byte after the
   stream header XORed with #x5A (chipz before 0.8.4 signalled SIMPLE-ERROR /
   TYPE-ERROR for most of these)."
  (flet ((check (bad label)
           (let ((e (handler-case (decompress bad :algorithm :bzip2)
                      (error (e) e))))
             (ok (or (equalp e *hello-lf*)
                     (and (typep e 'compression-error)
                          (typep (compression-error-cause e) 'chipz:chipz-error)))
                 (format nil "~a: ~s" label (if (typep e 'condition) (type-of e) e))))))
    (dolist (end '(20 30))
      (check (subseq *hello-bz2* 0 end) (format nil "truncated to ~d bytes" end)))
    (loop for i from 10 below (length *hello-bz2*)
          do (let ((bad (copy-seq *hello-bz2*)))
               (setf (aref bad i) (logxor (aref bad i) #x5a))
               (check bad (format nil "byte ~d XOR #x5A" i))))))

(deftest tar-bz2-open
  (let* ((tar (write-archive-bytes `(("hi.txt" ,*hello-lf*)) :format :tar))
         (archive (open-archive tar :format :tar)))
    (ok (equalp *hello-lf* (read-entry archive "hi.txt")))
    (ok (signals (write-archive-bytes '(("a" "b")) :format :tar.bz2)
                 'unsupported-algorithm))))

(deftest xz-still-unsupported
  (ok (signals (decompress #(1 2 3) :algorithm :xz) 'unsupported-algorithm)))

;;; compression-protocol#18: names are sized and split in bytes, written
;;; full width, read back as UTF-8; names that do not fit ustar get a PAX
;;; header (:tar) or signal TAR-NAME-ERROR (:ustar).

(defun %tar-names (bytes)
  (mapcar #'archive-entry-name (archive-entries (open-archive bytes :format :tar))))

(defun %tar-roundtrip (names &key (format :tar))
  "Write one entry per name (data = the name), read back names and data."
  (let* ((bytes (write-archive-bytes (mapcar (lambda (n) (list n n)) names)
                                     :format format))
         (archive (open-archive bytes :format :tar)))
    (values (mapcar #'archive-entry-name (archive-entries archive))
            (mapcar (lambda (n) (encoding-protocol:decode (read-entry archive n)))
                    names)
            bytes)))

(deftest-parametrize tar-name-roundtrip-boundaries
    ((name)
     ((make-string 99 :initial-element #\a))
   ((make-string 100 :initial-element #\a))
   ((make-string 101 :initial-element #\a))
   ((make-string 300 :initial-element #\a))
   ((concatenate 'string (make-string 155 :initial-element #\p) "/"
                 (make-string 100 :initial-element #\n)))
   ((concatenate 'string (make-string 156 :initial-element #\p) "/"
                 (make-string 100 :initial-element #\n)))
   ((format nil "~{~a~^/~}" (loop repeat 40 collect "segment")))
   ("trailing space ")
   ("café")
   ("日本語/ファイル.txt")
   ((make-string 50 :initial-element #\é))
   ((make-string 51 :initial-element #\é))
   ((concatenate 'string (make-string 77 :initial-element #\p) "/"
                 (make-string 50 :initial-element #\é))))
  (multiple-value-bind (names data) (%tar-roundtrip (list name))
    (ok (equal (list name) names) (format nil "~d chars" (length name)))
    (ok (equal (list name) data))))

(deftest tar-full-width-names-stay-distinct
  (let* ((stem (make-string 99 :initial-element #\a))
         (a (concatenate 'string stem "1"))
         (b (concatenate 'string stem "2")))
    (multiple-value-bind (names data bytes) (%tar-roundtrip (list a b))
      (ok (equal (list a b) names))
      (ok (equal (list a b) data))
      ;; 100 bytes fit ustar: no PAX header, no NUL in the name field.
      (ok (= (+ 512 512 512 512 1024) (length bytes)))
      (ok (= (char-code #\1) (aref bytes 99))))))

(deftest tar-ustar-prefix-split-in-bytes
  ;; 154 + 1 + 98 bytes: ustar prefix/name, no PAX header.
  (let* ((name (concatenate 'string (make-string 77 :initial-element #\é) "/"
                            (make-string 98 :initial-element #\n)))
         (bytes (write-archive-bytes (list (list name "")) :format :ustar)))
    (ok (= (+ 512 1024) (length bytes)))
    (ok (equal (list name) (%tar-names bytes)))))

(deftest tar-ustar-rejects-names-that-do-not-fit
  (let ((long (make-string 101 :initial-element #\a)))
    (ok (signals (write-archive-bytes (list (list long "x")) :format :ustar)
                 'tar-name-error))
    (ok (signals (write-archive-bytes (list (list long "x")) :format :ustar)
                 'archive-error))
    ;; 51 × é = 102 bytes, 51 characters.
    (ok (signals (write-archive-bytes
                  (list (list (make-string 51 :initial-element #\é) "x"))
                  :format :ustar)
                 'tar-name-error))))

(deftest tar-unrepresentable-names-signal-before-writing
  (dolist (bad (list "" "/" (format nil "a~cb" #\Nul) (string (code-char #xD800))))
    (dolist (format '(:tar :ustar))
      (let ((e (handler-case (progn (write-archive-bytes (list (list bad "x"))
                                                         :format format)
                                    nil)
                 (error (e) e))))
        (ok (typep e 'tar-name-error) (format nil "~s ~s: ~s" bad format (type-of e)))
        (ok (and (typep e 'tar-name-error) (equal bad (tar-name-error-name e))))))))

(deftest tar-name-error-use-value-restart
  (let ((bytes (handler-bind ((tar-name-error
                                (lambda (c) (use-value "fixed.txt" c))))
                 (write-archive-bytes
                  (list (list "ok.txt" "1")
                        (list (format nil "a~cb" #\Nul) "2"))
                  :format :tar))))
    (let ((archive (open-archive bytes :format :tar)))
      (ok (equal '("ok.txt" "fixed.txt")
                 (mapcar #'archive-entry-name (archive-entries archive))))
      (ok (string= "2" (encoding-protocol:decode (read-entry archive "fixed.txt")))))))

(defun %fixture (name)
  (asdf:system-relative-pathname "compression-protocol/tests"
                                 (concatenate 'string "tests/fixtures/" name)))

(defparameter *python-names*
  (list (concatenate 'string "deep/" (make-string 140 :initial-element #\x) "/"
                     (make-string 120 :initial-element #\y) "/leaf.txt")
        "café/naïve-ファイル.txt"
        (make-string 101 :initial-element #\z))
  "Entries of tests/fixtures/python-{pax,gnu}.tar, written by CPython tarfile.")

(deftest-parametrize tar-reads-foreign-long-names
    ((fixture) ("python-pax.tar") ("python-gnu.tar"))
  (let ((archive (open-archive (%fixture fixture) :format :tar)))
    (ok (equal *python-names* (mapcar #'archive-entry-name (archive-entries archive))))
    (loop for n in *python-names* for i from 0
          do (ok (string= (format nil "entry ~d~%" i)
                          (encoding-protocol:decode (read-entry archive n)))))))

;;; compression-protocol#47: entry mode bits.

(deftest tar-mode-bits-roundtrip
  (let* ((bytes (write-archive-bytes
                 '(("bin/run" "#!/bin/sh" :mode #o755)
                   ("etc/conf" "x=1" :mode #o644)
                   ("plain.txt" "hi")
                   ("dir/" :directory)
                   ("secret/" :directory :mode #o700))
                 :format :tar.gz))
         (archive (open-archive bytes :format :tar.gz)))
    (flet ((mode (name)
             (archive-entry-mode
              (find name (archive-entries archive)
                    :key #'archive-entry-name :test #'string=))))
      (ok (= #o755 (mode "bin/run")))
      (ok (= #o644 (mode "etc/conf")))
      (testing "defaults stay 0644 for files and 0755 for directories"
        (ok (= #o644 (mode "plain.txt")))
        (ok (= #o755 (mode "dir/"))))
      (ok (= #o700 (mode "secret/"))))))

(deftest tar-mode-of-foreign-entries
  (dolist (file '("python-pax.tar" "python-gnu.tar"))
    (ok (every (lambda (e) (eql #o644 (archive-entry-mode e)))
               (archive-entries (open-archive (%fixture file) :format :tar))))))

(deftest tar-mode-out-of-range-signals
  (ok (signals (write-archive-bytes '(("a" "x" :mode #o10000000)) :format :tar)
               'archive-error))
  (ok (signals (write-archive-bytes '(("a" "x" :mode -1)) :format :tar)
               'archive-error)))

;;; compression-protocol#50: tar mtime is a Unix time, :date is honoured.

(defconstant +unix-epoch+ (encode-universal-time 0 0 0 1 1 1970 0))

(deftest tar-date-of-foreign-entries
  ;; CPython tarfile wrote mtime 1700000000 (2023-11-14 22:13:20 UTC).
  (dolist (file '("python-pax.tar" "python-gnu.tar"))
    (ok (every (lambda (e) (eql (+ +unix-epoch+ 1700000000) (archive-entry-date e)))
               (archive-entries (open-archive (%fixture file) :format :tar))))))

(deftest tar-date-roundtrip
  (let* ((wide (encode-universal-time 20 13 22 14 11 2023 0))
         (own (encode-universal-time 1 2 3 4 5 2001 0))
         (long-name (make-string 300 :initial-element #\n)))
    (dolist (format '(:tar :tar.gz))
      (let* ((bytes (write-archive-bytes
                     `(("a.txt" "a") ("b.txt" "b" :date ,own) (,long-name "c"))
                     :format format :date wide))
             (dates (mapcar #'archive-entry-date
                            (archive-entries (open-archive bytes :format format)))))
        (ok (equal (list wide own wide) dates))))))

(deftest tar-default-date-is-fixed
  (let ((one (write-archive-bytes '(("a" "x") ("d/" :directory)) :format :tar)))
    (sleep 1.1)
    (ok (equalp one (write-archive-bytes '(("a" "x") ("d/" :directory)) :format :tar)))
    (ok (every (lambda (e)
                 (eql (encode-universal-time 0 0 0 1 1 1980 0) (archive-entry-date e)))
               (archive-entries (open-archive one :format :tar))))))

(deftest tar-date-before-1970-signals
  (ok (signals (write-archive-bytes '(("a" "x")) :format :tar
                                                 :date (encode-universal-time 0 0 0 1 1 1969 0))
               'archive-error)))

;;; compression-protocol#63: entry type and link name, against CPython tarfile.

(defparameter *python-links*
  (with-open-file (in (%fixture "python-links.sexp")) (read in))
  "(:name :type :link) of each entry of tests/fixtures/python-links-*.tar as
CPython tarfile reads it (python_link_types.py).")

(defun %entry-row (entry)
  "ENTRY as a python-links.sexp row; tarfile drops a directory's trailing slash."
  (list :name (string-right-trim "/" (archive-entry-name entry))
        :type (archive-entry-type entry)
        :link (archive-entry-link-name entry)))

(deftest-parametrize tar-entry-type-and-link-name
    ((fixture) ("python-links-gnu.tar") ("python-links-pax.tar"))
  (let ((archive (open-archive (%fixture fixture) :format :tar))
        (walked '()))
    (ok (equal *python-links* (mapcar #'%entry-row (archive-entries archive))))
    (do-archive-stream ((entry stream) (%fixture fixture))
      (declare (ignore stream))
      (push (%entry-row entry) walked))
    (ok (equal *python-links* (nreverse walked)))))

(deftest archive-entry-type-of-written-entries
  (let ((tar (open-archive (write-archive-bytes '(("a" "x") ("d/" "")) :format :tar)
                           :format :tar))
        (zip (open-archive (write-archive-bytes '(("a" "x")) :format :zip))))
    (ok (equal '(:file :directory) (mapcar #'archive-entry-type (archive-entries tar))))
    (ok (equal '(nil nil) (mapcar #'archive-entry-link-name (archive-entries tar))))
    (ok (null (archive-entry-type (first (archive-entries zip)))))))
