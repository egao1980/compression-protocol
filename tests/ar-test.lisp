(in-package #:compression-protocol/tests)

;;; compression-protocol#66: ar archives, the variant dpkg-deb writes.
;;; Fixtures: tests/fixtures/ar_fixtures.sh (dpkg-deb and GNU ar).

(defun %file-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun %write-octets (octets path)
  (with-open-file (out path :direction :output :if-exists :supersede
                            :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

(defun %ascii (&rest strings)
  "STRINGS joined, as octets; `|' stands for a line feed."
  (encoding-protocol:encode
   (substitute (code-char 10) #\| (apply #'concatenate 'string strings))))

(defun %ar-contents (octets)
  "((name text) ...) of the ar archive OCTETS."
  (let ((archive (open-archive octets :format :ar)))
    (mapcar (lambda (e)
              (list (archive-entry-name e)
                    (encoding-protocol:decode (read-entry archive e))))
            (archive-entries archive))))

(defparameter *deb-date* (encode-universal-time 0 0 0 1 1 2026 0)
  "SOURCE_DATE_EPOCH of ar_fixtures.sh.")

(defparameter *tiny-ar*
  (%ascii "!<arch>|"
          "a               315532800   0     0     100644  3         `|"
          "odd" "|"
          "b               0           7     8     100755  2         `|"
          "hi")
  "The bytes of two members: an odd size with its padding, then every key.")

(deftest ar-known-bytes
  (ok (equalp *tiny-ar*
              (write-archive-bytes
               `(("a" "odd")
                 ("b" "hi" :mode #o755 :uid 7 :gid 8
                      :date ,(encode-universal-time 0 0 0 1 1 1970 0)))
               :format :ar)))
  (ok (equalp (%ascii "!<arch>|") (write-archive-bytes '() :format :ar)))
  (ok (null (archive-entries (open-archive (%ascii "!<arch>|") :format :ar)))))

(deftest ar-roundtrip
  (let* ((name16 (make-string 16 :initial-element #\n))
         (accented (format nil "~c.txt" (code-char #xE9)))
         (binary (coerce (loop for i below 257 collect (mod i 256))
                         '(vector (unsigned-byte 8))))
         (bytes (write-archive-bytes `((,name16 ,binary :mode #o600)
                                       ("empty" "")
                                       (,accented "x"))
                                     :format :ar :date *deb-date*))
         (archive (open-archive bytes :format :ar)))
    (ok (eq :ar (archive-format archive)))
    (ok (equal (list name16 "empty" accented)
               (mapcar #'archive-entry-name (archive-entries archive))))
    (ok (equalp binary (read-entry archive name16)))
    (ok (equalp #() (read-entry archive "empty")))
    (ok (equal '(257 0 1)
               (mapcar #'archive-entry-uncompressed-size (archive-entries archive))))
    (ok (equal '(#o600 #o644 #o644)
               (mapcar #'archive-entry-mode (archive-entries archive))))
    (ok (every (lambda (e) (= *deb-date* (archive-entry-date e)))
               (archive-entries archive)))
    (ok (every (lambda (e) (eq :file (archive-entry-type e)))
               (archive-entries archive)))
    (ok (signals (read-entry archive "missing") 'archive-error))
    (ok (signals (read-entry archive name16 :max-size 256)
                 'compression-limit-exceeded))))

(deftest ar-output-is-deterministic
  (let ((entries '(("a" "1") ("b" "22"))))
    (ok (equalp (write-archive-bytes entries :format :ar)
                (write-archive-bytes entries :format :ar)))))

(deftest ar-rewrites-dpkg-deb-byte-for-byte
  (let* ((deb (%file-octets (%fixture "dpkg-hello.deb")))
         (archive (open-archive deb :format :ar))
         (entries (archive-entries archive)))
    (ok (equal '("debian-binary" "control.tar.gz" "data.tar.gz")
               (mapcar #'archive-entry-name entries)))
    (ok (every (lambda (e) (and (= #o644 (archive-entry-mode e))
                                (= *deb-date* (archive-entry-date e))))
               entries))
    (ok (equalp deb (write-archive-bytes
                     (mapcar (lambda (e)
                               (list (archive-entry-name e) (read-entry archive e)))
                             entries)
                     :format :ar :date *deb-date*)))))

(deftest ar-reads-gnu-names
  (ok (equal `(("a.txt" "odd")
               ("sixteen-bytes-ab" "even")
               ("a-name-of-more-than-sixteen-bytes.txt" ,(format nil "long~%"))
               ("empty" ""))
             (%ar-contents (%file-octets (%fixture "gnu-names.a"))))))

(deftest ar-reads-bsd-names
  (testing "the name is the first octets of the data, NUL-padded"
    (let ((bytes (%ascii "!<arch>|"
                         "#1/20           0           0     0     100644  25        `|"
                         "a name of 18 bytes" (string (code-char 0)) (string (code-char 0))
                         "hello|")))
      (ok (equal '(("a name of 18 bytes" "hello")) (%ar-contents bytes)))
      (ok (= 5 (archive-entry-uncompressed-size
                (first (archive-entries (open-archive bytes :format :ar)))))))))

(deftest ar-skips-the-symbol-table
  (ok (equal '(("x.o" "code"))
             (%ar-contents
              (%ascii "!<arch>|"
                      "/               0           0     0     0       3         `|"
                      "abc|"
                      "x.o/            0           0     0     644     4         `|"
                      "code")))))

(deftest ar-skips-the-bsd-symbol-table
  (testing "as Apple's ar rc writes it, and with a short name"
    (ok (equal '(("x.o" "code"))
               (%ar-contents
                (%ascii "!<arch>|"
                        "#1/20           0           0     0     100644  24        `|"
                        "__.SYMDEF SORTED" (make-string 4 :initial-element (code-char 0))
                        "abcd"
                        "__.SYMDEF       0           0     0     100644  2         `|"
                        "ab"
                        "x.o             0           0     0     100644  4         `|"
                        "code"))))))

(deftest-parametrize ar-names-that-do-not-fit
    ((name) :ids ("empty" "17-bytes" "16-characters-17-bytes" "space" "slash" "newline" "nul")
     ("")
     ((make-string 17 :initial-element #\n))
     ((format nil "~a~c" (make-string 15 :initial-element #\n) (code-char #xE9)))
     ("a b")
     ("a/b")
     ((format nil "a~%b"))
     ((format nil "a~cb" (code-char 0))))
  (ok (signals (write-archive-bytes `((,name "x")) :format :ar) 'ar-name-error))
  (let* ((seen nil)
         (bytes (handler-bind ((ar-name-error
                                 (lambda (c)
                                   (setf seen c)
                                   (use-value "fixed" c))))
                  (write-archive-bytes `(("ok" "1") (,name "x")) :format :ar))))
    (ok (equal '(("ok" "1") ("fixed" "x")) (%ar-contents bytes)))
    (ok (typep seen 'archive-error))
    (ok (equal name (ar-name-error-name seen)))
    (ok (stringp (ar-name-error-reason seen)))))

(deftest-parametrize ar-entries-that-do-not-fit
    ((entry) :ids ("mode" "mode-type-bits" "date" "uid" "gid" "directory")
     ('("a" "x" :mode -1))
     ('("a" "x" :mode #o100644))
     ('("a" "x" :date 0))
     ('("a" "x" :uid 1000000))
     ('("a" "x" :gid -1))
     ('("a" :directory)))
  (ok (signals (write-archive-bytes (list entry) :format :ar) 'archive-error)))

(deftest-parametrize ar-damaged
    ((bytes) :ids ("nothing" "magic" "thin" "header-cut" "header-end" "size" "data-cut"
                   "long-name-without-table" "bsd-name-longer-than-data")
     ((%ascii ""))
     ((%ascii "!<arch>x"))
     ((%ascii "!<thin>|"))
     ((subseq *tiny-ar* 0 40))
     ((substitute 0 (char-code #\`) *tiny-ar*))
     ((%ascii "!<arch>|a               0           0     0     100644  -1        `|"))
     ((subseq *tiny-ar* 0 70))
     ((%ascii "!<arch>|/12             0           0     0     100644  0         `|"))
     ((%ascii "!<arch>|#1/9            0           0     0     100644  2         `|ab")))
  (ok (signals (open-archive bytes :format :ar) 'archive-error))
  (ok (signals (map-archive-stream (lambda (e s) (declare (ignore e)) (%slurp s))
                                   bytes :format :ar)
               'archive-error)))

(deftest ar-blank-name-signals
  (ok (signals (open-archive
                (%ascii "!<arch>|"
                        "                0           0     0     100644  0         `|")
                :format :ar)
               'archive-error)))

(deftest-parametrize ar-stream-walks-what-open-archive-reads
    ((bytes) :ids ("tiny" "deb" "gnu")
     (*tiny-ar*)
     ((%file-octets (%fixture "dpkg-hello.deb")))
     ((%file-octets (%fixture "gnu-names.a"))))
  (let ((listing (%listing bytes :ar)))
    (ok (plusp (length listing)))
    (ok (equalp listing (%walk bytes :format :ar)))
    (ok (equalp listing (%walk (%sequential bytes :chunk 7) :format :ar)))))

(deftest ar-stream-skips-and-limits
  (let ((bytes (write-archive-bytes '(("a" "1") ("big" "12345") ("c" "333")) :format :ar))
        (names '()))
    (testing "unread data is skipped"
      (map-archive-stream (lambda (e s) (declare (ignore s))
                            (push (archive-entry-name e) names))
                          bytes :format :ar)
      (ok (equal '("a" "big" "c") (reverse names))))
    (testing "max-size and its skip-entry restart"
      (ok (signals (%walk bytes :format :ar :max-size 4) 'compression-limit-exceeded))
      (ok (equal '("a" "c")
                 (handler-bind ((compression-limit-exceeded #'skip-entry))
                   (mapcar #'first (%walk bytes :format :ar :max-size 4))))))))

;;; The real tools. Skipped where they are missing, unless AR_PARITY=required
;;; (the CI leg that has both).

(defun %tool-reads-p (&rest command)
  "True when COMMAND, given the .deb fixture, runs."
  (ignore-errors
   (uiop:run-program (append command (list (namestring (%fixture "dpkg-hello.deb")))))
   t))

(defun %skip-tool (name)
  (if (equal "required" (uiop:getenv "AR_PARITY"))
      (fail (format nil "AR_PARITY=required, but ~a does not run" name))
      (skip (format nil "no ~a" name))))

(defun %call-with-directory (function)
  "Call FUNCTION with a fresh directory, deleted afterwards."
  (let ((dir (uiop:ensure-directory-pathname
              (merge-pathnames (format nil "ar-test-~36r"
                                       (random (expt 36 10) (make-random-state t)))
                               (uiop:temporary-directory)))))
    (ensure-directories-exist dir)
    (unwind-protect (funcall function dir)
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

;;; GNU ar keeps 15 bytes of a 16-byte name with no `/' after it, so the names
;;; written here have at most 15.

(deftest ar-live-parity
  (if (not (%tool-reads-p "ar" "t"))
      (%skip-tool "ar")
      (%call-with-directory
       (lambda (dir)
         (flet ((ar (&rest args)
                  (uiop:run-program (cons "ar" args) :directory dir :output :lines))
                (file (name) (merge-pathnames name dir)))
           (let ((entries `(("odd.txt" ,(%ascii "odd")) ("fifteen-bytes-a" ,(%ascii "even"))
                            ("empty" ,(%ascii "")) ("last.txt" ,(%ascii "12345")))))
             (testing "ar lists and extracts what the library writes"
               (%write-octets (write-archive-bytes entries :format :ar) (file "ours.a"))
               (ok (equal (mapcar #'first entries)
                          (mapcar (lambda (line) (string-right-trim '(#\Return) line))
                                  (ar "t" "ours.a"))))
               (ar "x" "ours.a")
               (ok (every (lambda (e) (equalp (second e) (%file-octets (file (first e)))))
                          entries)))
             (testing "the library reads what ar writes"
               (let ((names (append (mapcar #'first entries)
                                    '("a-name-of-more-than-sixteen-bytes.txt"))))
                 (%write-octets (%ascii "long|") (file (first (last names))))
                 (apply #'ar "rcS" "theirs.a" names)
                 (let ((archive (open-archive (file "theirs.a") :format :ar)))
                   (ok (equal names (mapcar #'archive-entry-name (archive-entries archive))))
                   (ok (every (lambda (n) (equalp (%file-octets (file n)) (read-entry archive n)))
                              names)))))))))))

(deftest ar-live-dpkg-deb
  (if (not (%tool-reads-p "dpkg-deb" "--info"))
      (%skip-tool "dpkg-deb")
      (%call-with-directory
       (lambda (dir)
         (let ((deb (merge-pathnames "ours.deb" dir)))
           (%write-octets
            (write-archive-bytes
             `(("debian-binary" ,(%ascii "2.0|"))
               ("control.tar.gz"
                ,(write-archive-bytes
                  `(("./control" ,(%ascii "Package: ours|Version: 1.2|Architecture: all|"
                                          "Maintainer: Nobody <nobody@example.invalid>|"
                                          "Description: written by compression-protocol|")))
                  :format :tar.gz))
               ("data.tar.gz"
                ,(write-archive-bytes '(("./usr/" :directory) ("./usr/ours.txt" "hi"))
                                      :format :tar.gz)))
             :format :ar)
            deb)
           (flet ((dpkg-deb (&rest args)
                    (uiop:run-program (append '("dpkg-deb") args) :output :string)))
             (ok (search "Package: ours" (dpkg-deb "--info" (namestring deb))))
             (ok (search "./usr/ours.txt" (dpkg-deb "--contents" (namestring deb))))))))))
