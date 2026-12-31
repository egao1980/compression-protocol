(in-package #:compression-protocol)

;;; ar(5), the common format: the global header, then members of a 60-byte
;;; ASCII header and their data, padded with a line feed to an even offset.
;;; Written as dpkg-deb writes a .deb: space-padded names with no trailing `/',
;;; the mode with its regular-file bits. Read also: GNU names (trailing `/',
;;; `//' table) and BSD names (`#1/N'). A symbol table (GNU `/' and `/SYM64/',
;;; BSD `__.SYMDEF...') is skipped; thin archives are refused.

(defconstant +ar-header-size+ 60)
(defconstant +ar-regular-file+ #o100000
  "S_IFREG, the file type bits of a member's mode.")

(defun %ar-magic ()
  (%utf-8-octets (format nil "!<arch>~c" (code-char 10))))

;;; Reading

(defun %ar-field (header start len)
  (string-right-trim " " (map 'string #'code-char (subseq header start (+ start len)))))

(defun %ar-number (header start len radix off)
  "A numeric header field; blank, as in GNU's special members, is 0."
  (let ((field (%ar-field header start len)))
    (cond ((string= field "") 0)
          ((%digits-value field radix))
          (t (%corrupt-archive :ar "bad number ~s in the header at ~d" field off)))))

(defun %ar-table-name (table start off)
  "The name at START of TABLE, the data of a GNU `//' member (NIL: none seen)."
  (unless (and table start (< start (length table)))
    (%corrupt-archive :ar "the member at ~d has no name in the long-name table" off))
  (let ((end (or (position-if (lambda (o) (or (= o 10) (= o 0))) table :start start)
                 (length table))))
    (when (and (> end start) (= (aref table (1- end)) (char-code #\/)))
      (decf end))
    (%tar-decode-name (subseq table start end))))

(defun %ar-short-name (header off)
  "The name in the name field, without the `/' GNU ar ends it with."
  (let ((last (position 32 header :end 16 :from-end t :test #'/=)))
    (unless last
      (%corrupt-archive :ar "the member at ~d has no name" off))
    (%tar-decode-name
     (subseq header 0 (if (= (aref header last) (char-code #\/)) last (1+ last))))))

(defun %walk-ar-stream (function in max-size)
  "Call FUNCTION on each member of the ar archive read from IN."
  (let ((magic (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
        (header (make-array +ar-header-size+ :element-type '(unsigned-byte 8)))
        (buffer (make-array 4096 :element-type '(unsigned-byte 8)))
        (names nil)                     ; data of the GNU `//' member
        (off 8))                        ; offset of HEADER in the archive
    (%read-fully in magic 0 8)
    (unless (equalp magic (%ar-magic))
      (error 'archive-error
             :message (if (search (%utf-8-octets "!<thin>") magic)
                          "a thin ar archive holds no member data"
                          "not an ar archive: no !<arch> header")))
    (loop
      (let ((got (%read-fully in header 0 +ar-header-size+)))
        (when (zerop got)
          (return))
        (unless (and (= got +ar-header-size+)
                     (= (aref header 58) (char-code #\`))
                     (= (aref header 59) 10))
          (%corrupt-archive :ar "no member header at ~d" off)))
      (let ((field (%ar-field header 0 16))
            (size (%ar-number header 48 10 10 off)))
        (flet ((hand-out (name name-size)
                 ;; NAME-SIZE octets of the data were the name (BSD).
                 (let ((data-size (- size name-size)))
                   (if (eql 0 (search "__.SYMDEF" name)) ; the BSD symbol table
                       (%skip-data in data-size buffer :ar off size)
                       (%hand-out-entry
                        function
                        (make-instance 'archive-entry
                                       :name name
                                       :type :file
                                       :uncompressed-size data-size
                                       :compressed-size data-size
                                       :header-offset (+ off +ar-header-size+ name-size)
                                       :mode (logand #o7777 (%ar-number header 40 8 8 off))
                                       :date (+ +unix-epoch+ (%ar-number header 16 12 10 off)))
                        in buffer :ar off max-size))))
               (prefix-p (prefix)
                 (eql 0 (search prefix field))))
          (cond
            ((string= field "//")
             (setf names (%read-record in size :ar off)))
            ((member field '("/" "/SYM64/") :test #'string=)
             (%skip-data in size buffer :ar off size))
            ((prefix-p "/")
             (hand-out (%ar-table-name names (%digits-value (subseq field 1) 10) off) 0))
            ((prefix-p "#1/")
             (let ((name-size (%digits-value (subseq field 3) 10)))
               (unless (and name-size (<= name-size size))
                 (%corrupt-archive :ar "bad BSD name length at ~d" off))
               (hand-out (%name-field (%read-record in name-size :ar off) 0 name-size)
                         name-size)))
            (t (hand-out (%ar-short-name header off) 0))))
        ;; The last member's padding may be missing.
        (when (and (oddp size) (zerop (%skip-octets in 1 buffer)))
          (return))
        (incf off (+ +ar-header-size+ size (mod size 2)))))
    nil))

(defun %open-ar-archive (source)
  (let* ((bytes (ensure-octets (if (and (vectorp source) (not (stringp source)))
                                   source
                                   (%source-bytes source))))
         (archive (make-instance 'octets-archive :format :ar :bytes bytes))
         (entries '()))
    (%walk-ar-stream (lambda (entry stream)
                       (declare (ignore stream))
                       (push entry entries))
                     (buffer-protocol:make-octet-input-stream bytes)
                     nil)
    (setf (%octets-archive-entries archive) (nreverse entries))
    archive))

;;; Writing

(defun %ar-name-problem (name)
  "Why NAME cannot be an ar member name, or NIL."
  (cond
    ((%tar-name-problem name))
    ((find-if (lambda (c) (or (find c " /") (< (char-code c) 32))) name)
     "the name contains a space, `/' or a control character")
    ((> (length (%utf-8-octets name)) 16)
     (format nil "~:d UTF-8 bytes do not fit the 16-byte name field"
             (length (%utf-8-octets name))))))

(defun %ar-name-octets (given)
  "GIVEN as the octets of a member name, or AR-NAME-ERROR; the USE-VALUE
restart retries with another name."
  (loop
    (restart-case
        (let* ((name (string given))
               (problem (%ar-name-problem name)))
          (unless problem
            (return (%utf-8-octets name)))
          (error 'ar-name-error :name given :reason problem))
      (use-value (new-name)
        :report "Use another name for this member."
        :interactive (lambda ()
                       (format *query-io* "New member name: ")
                       (force-output *query-io*)
                       (list (read-line *query-io*)))
        (setf given new-name)))))

(defun %write-ar-bytes (entries &key (date +dos-epoch+))
  "ENTRIES as ar octets: (name data &key mode date uid gid). DATE is the
archive-wide default an entry's :date overrides."
  (let ((out (buffer-protocol:make-octet-builder)))
    (%push-octets (%ar-magic) out)
    (dolist (given entries)
      (destructuring-bind (name data &key (mode #o644) ((:date entry-date) date)
                                       (uid 0) (gid 0))
          given
        (flet ((check (value type what)
                 (unless (typep value type)
                   (error 'archive-error
                          :message (format nil "ar member ~a: ~a ~s is not ~s"
                                           name what value type)))))
          (check mode '(integer 0 #o7777) "mode")
          (check entry-date `(integer ,+unix-epoch+) "date")
          (check uid '(integer 0 999999) "uid")
          (check gid '(integer 0 999999) "gid")
          (check data '(or string vector) "data")
          (let ((payload (ensure-octets data))
                (name-octets (%ar-name-octets name)))
            (check (length payload) '(integer 0 9999999999) "size")
            (%push-octets name-octets out)
            (%push-octets
             (%utf-8-octets
              (format nil "~va~12a~6a~6a~8a~10a`~c"
                      (- 16 (length name-octets)) ""
                      (- entry-date +unix-epoch+) uid gid
                      (format nil "~o" (logior +ar-regular-file+ mode))
                      (length payload) (code-char 10)))
             out)
            (%push-octets payload out)
            (when (oddp (length payload))
              (%push-octets (%utf-8-octets (string (code-char 10))) out))))))
    (buffer-protocol:builder-octets out)))
