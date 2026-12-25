(in-package #:compression-protocol/tests)

;;; compression-protocol#48: walk a tar on a non-seekable stream, one entry
;;; at a time, each entry's data as a bounded binary input stream.
;;; Contract: docs/tar-stream.md. MAP-ARCHIVE-STREAM and DO-ARCHIVE-STREAM are
;;; new exports; this file names them unqualified so it compiles before they
;;; exist.

(defun %sequential (octets &key (chunk 1000))
  "OCTETS as a Gray binary input stream with no FILE-POSITION: CHUNK-sized
pieces, all of them ready."
  (let ((chunks (loop for start from 0 below (length octets) by chunk
                      collect (subseq octets start (min (length octets) (+ start chunk))))))
    (compression-protocol/testing:make-paced-source chunks :released (length chunks))))

(defun %slurp (stream)
  "Every octet left on STREAM, read in 777-octet blocks."
  (let ((buf (make-array 777 :element-type '(unsigned-byte 8)))
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for n = (read-sequence buf stream)
          while (plusp n)
          do (loop for i below n do (vector-push-extend (aref buf i) out)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun %walk (source &rest args)
  "((name size mode date directory-p octets) ...) from MAP-ARCHIVE-STREAM."
  (let ((seen '()))
    (apply #'map-archive-stream
           (lambda (entry stream)
             (push (list (archive-entry-name entry)
                         (archive-entry-uncompressed-size entry)
                         (archive-entry-mode entry)
                         (archive-entry-date entry)
                         (archive-entry-directory-p entry)
                         (%slurp stream))
                   seen))
           source args)
    (nreverse seen)))

(defun %listing (bytes format)
  "The same list, from OPEN-ARCHIVE and READ-ENTRY on BYTES."
  (let ((archive (open-archive bytes :format format)))
    (mapcar (lambda (e)
              (list (archive-entry-name e)
                    (archive-entry-uncompressed-size e)
                    (archive-entry-mode e)
                    (archive-entry-date e)
                    (archive-entry-directory-p e)
                    (if (archive-entry-directory-p e)
                        (make-array 0 :element-type '(unsigned-byte 8))
                        (read-entry archive e))))
            (archive-entries archive))))

(defparameter *stream-entries*
  (list (list "bin/run.sh" (format nil "#!/bin/sh~%echo hi~%") :mode #o755
              :date (encode-universal-time 5 4 3 2 1 2025 0))
        (list "empty.txt" "")
        (list "dir/" :directory :mode #o700)
        (list (concatenate 'string "deep/" (make-string 150 :initial-element #\d) "/leaf.txt")
              "under a ustar prefix")
        (list (make-string 300 :initial-element #\p) "under a pax path")
        (list "block.bin" (make-array 512 :element-type '(unsigned-byte 8) :initial-element 7))
        (list "odd.bin" (make-array 1025 :element-type '(unsigned-byte 8) :initial-element 9)))
  "Entries around the 512-octet block and name-field edges.")

(deftest-parametrize tar-stream-walks-what-open-archive-reads
    ((format) (:tar) (:tar.gz) (:tgz) (:ustar))
  (let* ((entries (if (eq format :ustar)
                      (remove-if (lambda (e) (> (length (first e)) 255)) *stream-entries*)
                      *stream-entries*))
         (bytes (write-archive-bytes entries :format format
                                             :date (encode-universal-time 0 30 9 25 12 2026 0))))
    (testing "from an octet vector"
      (ok (equalp (%listing bytes format) (%walk bytes :format format))))
    (testing "from a non-seekable stream"
      (ok (equalp (%listing bytes format) (%walk (%sequential bytes) :format format))))))

(deftest tar-stream-reads-a-pathname
  (dolist (file '("python-pax.tar" "python-gnu.tar"))
    (let ((walked (%walk (%fixture file) :format :tar)))
      (ok (equal *python-names* (mapcar #'first walked)) file)
      (ok (equalp (%listing (%fixture file) :tar) walked) file))))

(deftest tar-stream-skips-what-is-not-read
  (let* ((bytes (write-archive-bytes *stream-entries* :format :tar.gz))
         (expected (%listing bytes :tar.gz))
         (seen '()))
    (map-archive-stream
     (lambda (entry stream)
       ;; Read nothing, one octet, or ten, by turns; the next entry is still right.
       (let ((want (nth (mod (length seen) 3) '(0 1 10))))
         (push (list (archive-entry-name entry)
                     (let ((buf (make-array want :element-type '(unsigned-byte 8))))
                       (subseq buf 0 (read-sequence buf stream))))
               seen)))
     (%sequential bytes) :format :tar.gz)
    (setf seen (nreverse seen))
    (ok (equal (mapcar #'first expected) (mapcar #'first seen)))
    (loop for (name . rest) in expected
          for (nil got) in seen
          do (ok (equalp got (subseq (car (last rest)) 0 (length got))) name))))

(deftest tar-stream-entry-stream-is-bounded
  (let ((bytes (write-archive-bytes '(("a" "abc") ("b" "defg")) :format :tar))
        (seen '()))
    (map-archive-stream
     (lambda (entry stream)
       (push (list (archive-entry-name entry)
                   (loop for b = (read-byte stream nil :eof)
                         until (eq b :eof) collect b)
                   (read-byte stream nil :eof)
                   (input-stream-p stream)
                   (subtypep (stream-element-type stream) '(unsigned-byte 8)))
             seen))
     bytes :format :tar)
    (ok (equal '(("a" (97 98 99) :eof t t) ("b" (100 101 102 103) :eof t t))
               (nreverse seen)))))

(deftest tar-stream-does-not-close-the-source
  (let* ((bytes (write-archive-bytes '(("a" "abc")) :format :tar))
         (source (%sequential bytes)))
    (map-archive-stream (lambda (entry stream) (declare (ignore entry)) (close stream))
                        source :format :tar)
    (ok (open-stream-p source))))

(deftest tar-stream-returns-nil-and-walks-empty-archives
  (let ((calls 0))
    (ok (null (map-archive-stream (lambda (e s) (declare (ignore e s)) (incf calls))
                                  (write-archive-bytes '() :format :tar) :format :tar)))
    (ok (zerop calls))))

(deftest tar-stream-large-entry-is-not-buffered
  ;; 4 MB stored entry, copied out in 64 KiB blocks.
  (let* ((size (* 4 1024 1024))
         (data (let ((v (make-array size :element-type '(unsigned-byte 8))))
                 (dotimes (i size v) (setf (aref v i) (mod (* i 13) 256)))))
         (bytes (write-archive-bytes (list (list "big.bin" data)) :format :tar))
         (source (%sequential bytes :chunk 65536))
         (buf (make-array 65536 :element-type '(unsigned-byte 8)))
         (crc 0)
         (total 0)
         (consed nil))
    (let ((before #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0))
      (map-archive-stream
       (lambda (entry stream)
         (declare (ignore entry))
         (loop for n = (read-sequence buf stream)
               while (plusp n)
               do (setf crc (crc32 buf :end n :crc crc))
                  (incf total n)))
       source :format :tar)
      (setf consed (- #+sbcl (sb-ext:get-bytes-consed) #-sbcl 0 before)))
    (ok (= size total))
    (ok (= (crc32 data) crc))
    #+sbcl (ok (< consed (* 1024 1024)) (format nil "~:d bytes consed" consed))))

(deftest tar-stream-truncated-archive-signals-archive-error
  (let* ((bytes (write-archive-bytes (list (list "a.bin" (make-array 2000 :element-type '(unsigned-byte 8)
                                                                          :initial-element 1))
                                           (list "b.txt" "after"))
                                     :format :tar)))
    (testing "cut inside the data of an entry"
      (ok (signals (%walk (%sequential (subseq bytes 0 1500)) :format :tar) 'archive-error)))
    (testing "cut inside a later header: the walk ends there, as OPEN-ARCHIVE (and tarfile) do"
      (ok (equal '("a.bin")
                 (mapcar #'first (%walk (%sequential (subseq bytes 0 (+ 512 2048 100)))
                                        :format :tar)))))
    (testing "a bad checksum"
      (let ((bad (copy-seq bytes)))
        (setf (aref bad 0) (char-code #\z))
        (ok (signals (%walk bad :format :tar) 'archive-error))))
    (testing "a cut gzip member"
      (let ((gz (write-archive-bytes '(("a" "abc")) :format :tar.gz)))
        (ok (signals (%walk (%sequential (subseq gz 0 (floor (length gz) 2))) :format :tar.gz)
                     'compression-error))))))

(deftest tar-stream-max-size
  (let ((bytes (write-archive-bytes '(("small" "abc") ("large" "0123456789")) :format :tar))
        (names '()))
    (ok (signals (map-archive-stream (lambda (e s) (declare (ignore s))
                                       (push (archive-entry-name e) names))
                                     bytes :format :tar :max-size 5)
                 'compression-limit-exceeded))
    (ok (equal '("small") names) "the entry past the limit is never handed out")
    (ok (= 2 (length (%walk bytes :format :tar :max-size 10))))))

;;; compression-protocol#62: SKIP-ENTRY and CONTINUE restarts on :max-size.

(defparameter *big-middle*
  (write-archive-bytes `(("one" "1") ("big" ,(make-string 2000 :initial-element #\b))
                         ("three" "333"))
                       :format :tar))

(defun %names-with-handler (handler &rest args)
  "(name octet-count) of each entry the walk of *BIG-MIDDLE* hands out, with HANDLER
bound for COMPRESSION-LIMIT-EXCEEDED."
  (let ((seen '()))
    (handler-bind ((compression-limit-exceeded handler))
      (apply #'map-archive-stream
             (lambda (e s) (push (list (archive-entry-name e) (length (%slurp s))) seen))
             (%sequential *big-middle* :chunk 100)
             :format :tar :max-size 100 args))
    (nreverse seen)))

(deftest tar-stream-skip-entry-restart
  (ok (equal '(("one" 1) ("three" 3))
             (%names-with-handler (lambda (c) (skip-entry c))))
      "skip-entry drops the big entry and the walk goes on")
  (ok (equal '(("one" 1) ("three" 3))
             (%names-with-handler (lambda (c) (declare (ignore c))
                                    (invoke-restart 'skip-entry))))))

(deftest tar-stream-continue-restart
  (ok (equal '(("one" 1) ("big" 2000) ("three" 3))
             (%names-with-handler #'continue))
      "continue hands the entry out anyway"))

(deftest skip-entry-without-restart-returns-nil
  (ok (null (skip-entry))))

(deftest tar-stream-refuses-zip-and-unknown-formats
  (let ((zip (write-archive-bytes '(("a" "abc")) :format :zip)))
    (ok (signals (map-archive-stream (lambda (e s) (declare (ignore e s))) zip :format :zip)
                 'compression-error))
    (ok (signals (map-archive-stream (lambda (e s) (declare (ignore e s))) zip :format :rar)
                 'compression-error))))

;;; tests/fixtures/python_hello_tar_bz2.py: CPython tarfile + bz2.

(deftest tar-stream-bz2
  (let ((walked (%walk (%sequential (with-open-file (f (%fixture "python-hello.tar.bz2") :element-type '(unsigned-byte 8))
                                      (ensure-octets f))) :format :tar.bz2)))
    (ok (equal '("hello.txt") (mapcar #'first walked)))
    (ok (equalp (encoding-protocol:encode (format nil "hello~%")) (sixth (first walked))))))

(deftest tar-stream-macro
  (let ((bytes (write-archive-bytes '(("a" "abc") ("b" "de")) :format :tar)))
    ;; EVAL: the macro does not exist until the slice is built.
    (ok (equal '(("a" 3) ("b" 2))
               (eval `(let ((seen '()))
                        (do-archive-stream ((entry stream) ,bytes :format :tar)
                          (push (list (archive-entry-name entry) (length (%slurp stream))) seen))
                        (nreverse seen)))))))
