(in-package #:compression-protocol/tests)

;;; Damaged streams, every codec (compression-protocol#8).
;;; tests/fixtures/damaged-streams.sexp: truncated streams, bad magic, bad
;;; block and stream CRCs, random bit flips and byte changes, each with
;;; CPython's verdict (damaged_streams.py writes it).

(defparameter *damaged-streams*
  (with-open-file (s (%fixture "damaged-streams.sexp") :external-format :utf-8)
    (let ((*read-eval* nil)
          (*package* (find-package '#:compression-protocol/tests)))
      (read s)))
  "(:algorithm :name :python :hex [:output-size :output-crc32]) plists.")

(defun %damaged-outcome (thunk)
  "(:ok octets) when THUNK returns octets; :compression-error when it signals
   COMPRESSION-ERROR whose cause is chipz's condition; else the type of what
   it signalled."
  (handler-case (list :ok (funcall thunk))
    (compression-error (e)
      (if (typep (compression-error-cause e) 'chipz:chipz-error)
          :compression-error
          (type-of e)))
    (error (e) (type-of e))))

(defun %decompress-entry (entry)
  (%damaged-outcome
   (lambda () (decompress (%unhex (getf entry :hex)) :algorithm (getf entry :algorithm)))))

(defun %stream-entry (entry)
  (%damaged-outcome
   (lambda ()
     (let ((s (make-decompressing-stream
               (compression-protocol/testing:make-paced-source
                (list (%unhex (getf entry :hex))))
               :algorithm (getf entry :algorithm)))
           (buf (make-array 4096 :element-type '(unsigned-byte 8))))
       (coerce (loop for n = (read-sequence buf s)
                     while (plusp n)
                     append (coerce (subseq buf 0 n) 'list))
               '(vector (unsigned-byte 8)))))))

(defun %agrees-with-python-p (entry outcome)
  (if (eq (getf entry :python) :error)
      (eq outcome :compression-error)
      (and (consp outcome)
           (= (length (second outcome)) (getf entry :output-size))
           (= (crc32 (second outcome)) (getf entry :output-crc32)))))

(deftest damaged-streams-signal-compression-error
  "Damaged data of every codec signals COMPRESSION-ERROR, its CAUSE chipz's
   condition, from DECOMPRESS and from a decompressing stream: never a bare
   SIMPLE-ERROR or TYPE-ERROR."
  (dolist (algorithm '(:bzip2 :gzip :zlib :deflate))
    (let ((bad '()) (n 0))
      (dolist (entry *damaged-streams*)
        (when (eq (getf entry :algorithm) algorithm)
          (incf n)
          (dolist (outcome (list (%decompress-entry entry) (%stream-entry entry)))
            (unless (or (consp outcome) (eq outcome :compression-error))
              (push (list (getf entry :name) outcome) bad)))))
      (ok (null bad)
          (format nil "~(~a~): ~d of ~d streams signal something else~@[: ~s~]"
                  algorithm (length bad) n (subseq bad 0 (min 5 (length bad))))))))

(deftest damaged-streams-agree-with-python
  "DECOMPRESS fails where CPython's bz2 / zlib fail, and returns what they
   return where they succeed."
  (dolist (algorithm '(:bzip2 :gzip :zlib :deflate))
    (let ((disagree '()) (n 0))
      (dolist (entry *damaged-streams*)
        (when (eq (getf entry :algorithm) algorithm)
          (incf n)
          (unless (%agrees-with-python-p entry (%decompress-entry entry))
            (push (getf entry :name) disagree))))
      (ok (null disagree)
          (format nil "~(~a~): ~d of ~d agree with CPython~@[; not: ~s~]"
                  algorithm (- n (length disagree)) n
                  (subseq disagree 0 (min 8 (length disagree))))))))
