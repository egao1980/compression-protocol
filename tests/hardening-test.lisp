(in-package #:compression-protocol/tests)

;;; Findings of the 2026-12-17 review (cl-stack#892): compression-protocol
;;; #29 (tar numbers), #30 (gzip members), #31 (limits), #32 (internals).

(defmacro %within-seconds ((seconds) &body body)
  "BODY, failing with a timeout past SECONDS where the Lisp has one: a
   regression must not hang the suite."
  #+sbcl `(sb-ext:with-timeout ,seconds ,@body)
  #-sbcl (progn seconds `(progn ,@body)))

(defun %octets-of (string)
  (map '(simple-array (unsigned-byte 8) (*)) #'char-code string))

(defun %join (&rest vectors)
  (apply #'concatenate '(simple-array (unsigned-byte 8) (*)) vectors))

;;; compression-protocol#29: tar numeric fields

(defun %abc-tar ()
  (write-archive-bytes '(("a.txt" "aaa") ("b.txt" "bbb") ("c.txt" "ccc"))
                       :format :ustar))

(defun %put-field (bytes header start width octets)
  "Write OCTETS (a string or octet vector) at HEADER+START, NUL-padded to WIDTH."
  (let ((octets (if (stringp octets) (%octets-of octets) octets)))
    (dotimes (i width bytes)
      (setf (aref bytes (+ header start i))
            (if (< i (length octets)) (aref octets i) 0)))))

(defun %fix-checksum (bytes header)
  (let ((sum 0))
    (dotimes (i 512)
      (incf sum (if (<= 148 i 155) 32 (aref bytes (+ header i)))))
    (%put-field bytes header 148 8 (format nil "~6,'0o" sum))
    (setf (aref bytes (+ header 155)) 32)
    bytes))

(defun %tar-with-size (header size-field)
  (%fix-checksum (%put-field (%abc-tar) header 124 12 size-field) header))

(defun %pax-tar ()
  "A tar whose one entry has a pax `x' header (a 150-byte name), and the
   offset and length of that header's records."
  (let* ((bytes (write-archive-bytes (list (list (make-string 150 :initial-element #\n) "x"))
                                     :format :tar))
         (size (parse-integer (map 'string #'code-char (subseq bytes 124 135)) :radix 8)))
    (values bytes 512 size)))

(defun %pax-record (key value)
  "\"LEN KEY=VALUE\\n\" with LEN its own length."
  (let ((body (format nil " ~a=~a~%" key value)))
    (loop for total from (1+ (length body))
          when (= total (+ (length body) (length (princ-to-string total))))
            return (format nil "~d~a" total body))))

(defun %pax-tar-with-records (records)
  "%PAX-TAR with its records replaced by RECORDS (a string) and a comment
   record that fills the rest."
  (multiple-value-bind (bytes start size) (%pax-tar)
    (let* ((fill-len (- size (length records)))
           (filler (loop for pad from 0
                         for r = (%pax-record "comment" (make-string pad :initial-element #\c))
                         when (= (length r) fill-len) return r
                         when (> (length r) fill-len) do (error "no filler of ~d" fill-len))))
      (replace bytes (%octets-of (concatenate 'string records filler)) :start1 start)
      bytes)))

(defun %tar-outcome (bytes)
  "What opening BYTES as tar does: :opened, :archive-error, :timeout or
   another condition's type."
  (handler-case (%within-seconds (2)
                  (open-archive bytes :format :tar)
                  :opened)
    (archive-error () :archive-error)
    (error (e) (type-of e))
    (serious-condition () :timeout)))

(deftest tar-pax-filler-helper
  (ok (eq :opened (%tar-outcome (%pax-tar-with-records (%pax-record "path" "short")))))
  (ok (equal '("short")
             (mapcar #'archive-entry-name
                     (archive-entries
                      (open-archive (%pax-tar-with-records (%pax-record "path" "short"))
                                    :format :tar))))))

(deftest tar-bad-numbers-signal-archive-error
  (testing "negative size on the third header (walked backwards forever)"
    (ok (eq :archive-error (%tar-outcome (%tar-with-size 2048 "-0000003000")))))
  (testing "negative size on the first header"
    (ok (eq :archive-error (%tar-outcome (%tar-with-size 0 "-0000002000")))))
  (testing "signs and non-octal digits"
    (dolist (field '("+0000000003" "00000000009" "0000 000003" "0x3"))
      (ok (eq :archive-error (%tar-outcome (%tar-with-size 0 field))) field)))
  (testing "non-octal checksum"
    (ok (eq :archive-error
            (%tar-outcome (%put-field (%abc-tar) 0 148 8 "9999999")))))
  (testing "bad mtime"
    (ok (eq :archive-error
            (%tar-outcome (%fix-checksum (%put-field (%abc-tar) 0 136 12 "-1") 0)))))
  (testing "negative pax size"
    (ok (eq :archive-error
            (%tar-outcome (%pax-tar-with-records (%pax-record "size" "-5"))))))
  (testing "signed pax size"
    (ok (eq :archive-error
            (%tar-outcome (%pax-tar-with-records (%pax-record "size" "+1"))))))
  (testing "pax record lengths 0, 1, -5 and too short for its key"
    (dolist (head (list "0 path=x" "1 path=x" "-5 path=x" "5 path=x" "+9 path=x"))
      (ok (eq :archive-error
              (%tar-outcome (%pax-tar-with-records (format nil "~a~%" head))))
          head))))

(deftest tar-reads-gnu-base-256-size
  (let* ((field (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0))
         (bytes (progn (setf (aref field 0) #x80 (aref field 11) 3)
                       (%fix-checksum (%put-field (%abc-tar) 0 124 12 field) 0)))
         (archive (open-archive bytes :format :tar)))
    (ok (equalp (%octets-of "aaa") (read-entry archive "a.txt")))
    (ok (equalp (%octets-of "ccc") (read-entry archive "c.txt"))))
  (let ((field (make-array 12 :element-type '(unsigned-byte 8) :initial-element #xff)))
    (ok (eq :archive-error (%tar-outcome (%tar-with-size 0 field)))
        "a negative base-256 size")))

;;; compression-protocol#30: every gzip member, nothing after the last

(defun %gzip-of (&rest strings)
  (apply #'%join (mapcar (lambda (s) (compress s :algorithm :gzip)) strings)))

(defun %stream-text (bytes &key max-output (algorithm :gzip) (trailing-data :warn) chunked)
  "BYTES decoded through the decompressing stream, as a string. CHUNKED:
the source sends one octet per chunk."
  (let* ((source (compression-protocol/testing:make-paced-source
                  (if chunked
                      (map 'list (lambda (octet)
                                   (make-array 1 :element-type '(unsigned-byte 8)
                                                 :initial-element octet))
                           bytes)
                      (list bytes))
                  :released (if chunked (length bytes) 1)))
         (stream (if max-output
                     (make-decompressing-stream source :algorithm algorithm :max-output max-output
                                                       :trailing-data trailing-data)
                     (make-decompressing-stream source :algorithm algorithm
                                                       :trailing-data trailing-data)))
         (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (buf (make-array 7 :element-type '(unsigned-byte 8))))
    (loop for n = (read-sequence buf stream)
          while (plusp n)
          do (loop for i below n do (vector-push-extend (aref buf i) out)))
    (map 'string #'code-char out)))

(defun %decoded-text (bytes &rest keys)
  ;; KEYS may name another :algorithm: the first one wins
  (map 'string #'code-char (apply #'decompress bytes (append keys '(:algorithm :gzip)))))

(deftest-parametrize gzip-decodes-every-member
    ((strings)
     ((list "hello " "world"))
     ((list "a" "" "bc"))
     ((list "one " "two " "three")))
    (let ((bytes (apply #'%gzip-of strings))
        (text (apply #'concatenate 'string strings)))
    (ok (string= text (%decoded-text bytes)) "decompress")
    (ok (string= text (%decoded-text bytes :max-output 1000)) "decompress :max-output")
    (ok (string= text (%stream-text bytes)) "stream")
    (ok (string= text (%stream-text bytes :max-output 1000)) "stream :max-output")
    (ok (string= text (%decoded-text (%join bytes (make-array 7 :element-type '(unsigned-byte 8)
                                                                :initial-element 0))
                                     :trailing-data :ignore))
        "zero padding after the last member is dropped (:ignore)")))

(deftest gzip-truncated-member-signals
  (let ((cut (%join (%gzip-of "hello ") (subseq (%gzip-of "world") 0 12))))
    (ok (signals (decompress cut :algorithm :gzip) 'compression-error)
        "a truncated second member")))

(deftest gzip-members-stream-as-they-arrive
  (let* ((source (compression-protocol/testing:make-paced-source
                  (list (%gzip-of "hello ") (%gzip-of "world"))))
         (stream (make-decompressing-stream source :algorithm :gzip)))
    (ok (equalp (%octets-of "hello ")
                (compression-protocol/testing:read-available-octets stream)))
    (ok (not (listen stream)) "LISTEN is false between members while the sender pauses")
    (compression-protocol/testing:release-chunk source)
    (ok (listen stream))
    (ok (equalp (%octets-of "world")
                (compression-protocol/testing:read-available-octets stream)))
    (ok (zerop (length (compression-protocol/testing:read-available-octets stream))))))

;;; compression-protocol#34: every bzip2 stream, nothing after the last.
;;; tests/fixtures/bzip2-streams.sexp: streams joined end to end and what
;;; CPython's bz2.decompress makes of them (bzip2_streams.py writes it).

(defparameter *bzip2-streams*
  (with-open-file (s (%fixture "bzip2-streams.sexp") :external-format :utf-8)
    (let ((*read-eval* nil)
          (*package* (find-package '#:compression-protocol/tests)))
      (read s)))
  "(:name :hex :python-text) plists.")

(deftest bzip2-decodes-every-stream
  (dolist (entry *bzip2-streams*)
    (let ((bytes (%hex-octets (getf entry :hex)))
          (text (getf entry :python-text))
          (name (getf entry :name)))
      (%within-seconds (10)
        (ok (string= text (%decoded-text bytes :algorithm :bzip2)) (format nil "~A: decompress" name))
        (ok (string= text (%decoded-text bytes :algorithm :bz2 :max-output 1000))
            (format nil "~A: decompress :max-output" name))
        (ok (string= text (%stream-text bytes :algorithm :bzip2)) (format nil "~A: stream" name))
        (ok (string= text (%stream-text bytes :algorithm :bzip2 :max-output 1000))
            (format nil "~A: stream :max-output" name))
        (ok (signals (decompress bytes :algorithm :bzip2 :max-output (1- (length text)))
                     'compression-limit-exceeded)
            (format nil "~A: the limit counts every stream" name))))))

;;; compression-protocol#39: octets after the last stream or member that do
;;; not start one are trailing data: a TRAILING-DATA-WARNING with a CONTINUE
;;; restart, then the decoded data. tests/fixtures/trailing-data.sexp
;;; (trailing_data.py): the cases and what CPython's bz2 / gzip make of them.

(defparameter *trailing-data*
  (with-open-file (s (%fixture "trailing-data.sexp") :external-format :utf-8)
    (let ((*read-eval* nil)
          (*package* (find-package '#:compression-protocol/tests)))
      (read s)))
  "(:name :algorithm :hex :offset :tail :expect :python-text :python-error) plists.")

(defparameter *trailing-paths* '(:decompress :max-output :stream :chunked-stream)
  "Every way in: DECOMPRESS, DECOMPRESS :MAX-OUTPUT, the stream with all input
in one chunk, the stream with one octet per chunk.")

(defun %decode-path (path bytes algorithm &rest keys)
  "BYTES decoded as a string through PATH (see *TRAILING-PATHS*), with KEYS."
  (ecase path
    (:decompress (map 'string #'code-char (apply #'decompress bytes :algorithm algorithm keys)))
    (:max-output (map 'string #'code-char
                      (apply #'decompress bytes :algorithm algorithm :max-output 1000 keys)))
    (:stream (apply #'%stream-text bytes :algorithm algorithm keys))
    (:chunked-stream (apply #'%stream-text bytes :algorithm algorithm :chunked t keys))))

(defun %trailing-outcome (thunk &key restart)
  "THUNK's value, or :ERROR when it signals COMPRESSION-ERROR; second value
the TRAILING-DATA-WARNINGs a HANDLER-BIND saw; third the error. RESTART: the
restart the handler invokes (CONTINUE, MUFFLE-WARNING); NIL declines, so the
warning prints to *ERROR-OUTPUT*."
  (let ((seen '()))
    (handler-case
        (handler-bind ((trailing-data-warning
                         (lambda (c)
                           (push c seen)
                           (when restart
                             (invoke-restart (find-restart restart c))))))
          (values (funcall thunk) (reverse seen) nil))
      (compression-error (e) (values :error (reverse seen) e)))))

(defun %trailing-entries (expect)
  (remove expect *trailing-data* :key (lambda (entry) (getf entry :expect)) :test-not #'eq))

(defun %entry-text (entry)
  (if (search " two+" (getf entry :name)) "hello world" "hello "))

(deftest trailing-data-warns-and-returns-the-data
  (%within-seconds (60)
    (dolist (entry (%trailing-entries :trailing))
      (destructuring-bind (&key name algorithm hex offset tail python-text &allow-other-keys) entry
        (let ((bytes (%hex-octets hex))
              (text (%entry-text entry)))
          (dolist (path *trailing-paths*)
            (let ((printed (make-string-output-stream)))
              (multiple-value-bind (value seen)
                  (let ((*error-output* printed))
                    (%trailing-outcome (lambda () (%decode-path path bytes algorithm))))
                (ok (equal text value) (format nil "~A ~A: the data" name path))
                (ok (and (= 1 (length seen))
                         (= offset (trailing-data-offset (first seen)))
                         (= tail (trailing-data-count (first seen)))
                         (eq algorithm (trailing-data-algorithm (first seen))))
                    (format nil "~A ~A: one warning, ~D octets at ~D" name path tail offset))
                (ok (search "trailing" (get-output-stream-string printed))
                    (format nil "~A ~A: an unhandled warning prints" name path)))))
          (when python-text
            (ok (equal python-text text) (format nil "~A: Python's text" name))))))))

(deftest-parametrize trailing-data-restarts
    ((restart) ('continue) ('muffle-warning))
  (%within-seconds (60)
    (dolist (entry (%trailing-entries :trailing))
      (destructuring-bind (&key name algorithm hex &allow-other-keys) entry
        (dolist (path *trailing-paths*)
          (let ((printed (make-string-output-stream)))
            (multiple-value-bind (value seen)
                (let ((*error-output* printed))
                  (%trailing-outcome (lambda () (%decode-path path (%hex-octets hex) algorithm))
                                     :restart restart))
              (ok (and (equal (%entry-text entry) value)
                       (= 1 (length seen))
                       (zerop (length (get-output-stream-string printed))))
                  (format nil "~A ~A: ~(~A~) returns the data, nothing printed"
                          name path restart)))))))))

(deftest trailing-data-option
  (%within-seconds (60)
    (dolist (entry (%trailing-entries :trailing))
      (destructuring-bind (&key name algorithm hex offset tail &allow-other-keys) entry
        (dolist (path *trailing-paths*)
          (multiple-value-bind (value seen error)
              (%trailing-outcome
               (lambda () (%decode-path path (%hex-octets hex) algorithm :trailing-data :error)))
            (ok (and (eq :error value) (null seen)
                     (typep error 'trailing-data-error)
                     (= offset (trailing-data-offset error))
                     (= tail (trailing-data-count error)))
                (format nil "~A ~A: :error signals TRAILING-DATA-ERROR" name path)))
          (let ((printed (make-string-output-stream)))
            (multiple-value-bind (value seen)
                (let ((*error-output* printed))
                  (%trailing-outcome
                   (lambda () (%decode-path path (%hex-octets hex) algorithm :trailing-data :ignore))))
              (ok (and (equal (%entry-text entry) value) (null seen)
                       (zerop (length (get-output-stream-string printed))))
                  (format nil "~A ~A: :ignore returns the data, no condition" name path)))))))
    (ok (signals (decompress #() :trailing-data :strict) 'type-error) "an unknown policy")))

(deftest single-stream-trailing-data
  (%within-seconds (60)
    (dolist (algorithm '(:zlib :deflate))
      (let* ((encoded (compress (%hex-octets "68656c6c6f") :algorithm algorithm))
             (bytes (concatenate '(vector (unsigned-byte 8)) encoded #(0 1 2 3 4))))
        (dolist (path *trailing-paths*)
          (flet ((decode (policy)
                   (%decode-path path bytes algorithm :trailing-data policy)))
            (multiple-value-bind (value warnings)
                (%trailing-outcome (lambda () (decode :warn)) :restart 'muffle-warning)
              (ok (equal value "hello"))
              (ok (and (= 1 (length warnings))
                       (let ((warning (first warnings)))
                         (and (eq algorithm (trailing-data-algorithm warning))
                              (= (length encoded) (trailing-data-offset warning))
                              (= 5 (trailing-data-count warning)))))
                  (format nil "~A ~A reports the entire suffix" algorithm path)))
            (ok (signals (decode :error) 'trailing-data-error))
            (multiple-value-bind (value warnings)
                (%trailing-outcome (lambda () (decode :ignore)))
              (ok (and (equal value "hello") (null warnings))))))))))

(deftest raw-deflate-keeps-the-first-trailing-byte
  ;; Fixed Huffman block ending exactly at byte eight. The ninth byte
  ;; used to disappear into the decoder's bit buffer.
  (dolist (path *trailing-paths*)
    (multiple-value-bind (value warnings error)
        (%trailing-outcome
         (lambda ()
           (%decode-path path (%hex-octets "9b3071d2e4295301ff") :deflate
                         :trailing-data :error)))
      (declare (ignore value warnings))
      (ok (and (typep error 'trailing-data-error)
               (= 8 (trailing-data-offset error))
               (= 1 (trailing-data-count error)))
          (symbol-name path)))))

(deftest trailing-data-cut-stream-still-signals
  (%within-seconds (60)
    (dolist (entry (%trailing-entries :error))
      (destructuring-bind (&key name algorithm hex python-error &allow-other-keys) entry
        (dolist (path *trailing-paths*)
          (dolist (policy '(:warn :ignore :error))
            (multiple-value-bind (value seen error)
                (%trailing-outcome
                 (lambda () (%decode-path path (%hex-octets hex) algorithm :trailing-data policy)))
              (ok (and (eq :error value) (null seen)
                       (not (typep error 'trailing-data-error)))
                  (format nil "~A ~A ~S: COMPRESSION-ERROR" name path policy)))))
        (ok python-error (format nil "~A: Python raises too" name))))))

(deftest trailing-data-count-is-bounded
  (%within-seconds (60)
    (dolist (algorithm '(:gzip :bzip2))
      (let* ((base (if (eq algorithm :gzip)
                       (compress "hello " :algorithm :gzip)
                       (%hex-octets (getf (first *bzip2-streams*) :hex))))
             (bytes (%join base (make-array 200000 :element-type '(unsigned-byte 8)
                                                   :initial-element #xff))))
        (dolist (path '(:decompress :max-output :stream))
          (multiple-value-bind (value seen)
              (%trailing-outcome (lambda () (%decode-path path bytes algorithm))
                                 :restart 'muffle-warning)
            (declare (ignore value))
            (ok (and (= 1 (length seen))
                     (= (length base) (trailing-data-offset (first seen)))
                     (= +trailing-data-count-limit+ (trailing-data-count (first seen))))
                (format nil "~A ~A: the count stops at ~D" algorithm path
                        +trailing-data-count-limit+))))))))

;;; compression-protocol#31: limits on streams and compressed archives

(defun %zeros (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun %released-source (bytes)
  (compression-protocol/testing:make-paced-source (list bytes)))

(deftest-parametrize stream-max-output-is-enforced
    ((algorithm) (:zlib) (:gzip) (:deflate))
    (let ((bomb (compress (%zeros 1000000) :algorithm algorithm)))
    (testing "read-byte stops after the limit"
      (let ((stream (make-decompressing-stream (%released-source bomb)
                                               :algorithm algorithm :max-output 1000))
            (count 0))
        (ok (signals (loop (read-byte stream) (incf count)) 'compression-limit-exceeded))
        (ok (= 1000 count))))
    (testing "read-sequence signals at the limit"
      (let ((stream (make-decompressing-stream (%released-source bomb)
                                               :algorithm algorithm :max-output 10)))
        (ok (signals (read-sequence (%zeros 100000) stream) 'compression-limit-exceeded))))
    (testing "stream-read-available signals at the limit"
      (let ((stream (make-decompressing-stream (%released-source bomb)
                                               :algorithm algorithm :max-output 10)))
        (ok (signals (loop (when (zerop (stream-read-available stream (%zeros 4096)))
                             (return)))
                     'compression-limit-exceeded))))
    (testing "exactly the limit reads to the end"
      (let ((stream (make-decompressing-stream
                     (%released-source (compress (%zeros 1000) :algorithm algorithm))
                     :algorithm algorithm :max-output 1000))
            (buf (%zeros 4096)))
        (ok (= 1000 (read-sequence buf stream)))
        (ok (eq :eof (read-byte stream nil :eof)))))))

(deftest open-archive-max-size
  (let ((tgz (write-archive-bytes (list (list "zeros" (%zeros 100000))) :format :tar.gz)))
    (ok (signals (open-archive tgz :format :tar.gz :max-size 50000)
                 'compression-limit-exceeded))
    (ok (equalp (%zeros 100000)
                (read-entry (open-archive tgz :format :tgz :max-size 200000) "zeros")))
    (ok (signals (open-archive *hello-bz2* :format :tar.bz2 :max-size 3)
                 'compression-limit-exceeded))
    (ok (open-archive (write-archive-bytes '(("a" "b")) :format :tar) :format :tar
                                                                      :max-size 10)
        "an uncompressed archive takes the key")))

;;; compression-protocol#32: the backend uses the protocol's exports only

(deftest backend-uses-exports-only
  (let ((dir (asdf:system-relative-pathname "compression-backend-chipz" "src/backend-chipz/")))
    (dolist (file (directory (merge-pathnames "*.lisp" dir)))
      (let ((text (with-open-file (in file :external-format :utf-8)
                    (let ((s (make-string (file-length in))))
                      (subseq s 0 (read-sequence s in))))))
        (ok (not (or (search "compression-protocol::" text :test #'char-equal)
                     (search "stack-compression::" text :test #'char-equal)))
            (file-namestring file))))))
