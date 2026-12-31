(in-package #:compression-protocol)

;;; ustar (POSIX.1-1988) read/write, plus the POSIX.1-2001 pax `path'
;;; record. Names are UTF-8 octets: ≤100 bytes in the name field, or a
;;; ustar prefix (≤155) + "/" + name (≤100); longer names get a pax
;;; extended header (`:tar') or signal TAR-NAME-ERROR (`:ustar'). The
;;; reader also takes pax `path'/`size' and GNU `L' long names.

(defclass octets-archive (archive)
  ((bytes :initarg :bytes :reader %octets-archive-bytes)
   (entries :initform nil :accessor %octets-archive-entries))
  (:documentation "An archive held as BYTES, each entry's data verbatim at its
header-offset: tar and ar."))

(defconstant +tar-name-width+ 100)
(defconstant +tar-prefix-width+ 155)
(defconstant +tar-octal-size-max+ #o77777777777
  "Largest size the 12-byte octal field holds (11 digits).")

(defconstant +unix-epoch+ (encode-universal-time 0 0 0 1 1 1970 0)
  "Universal time of the Unix epoch: tar mtime 0.")

;;; Reading

(defun %field-end (bytes start len)
  "Index of the first NUL in BYTES[START, START+LEN), or START+LEN."
  (or (position 0 bytes :start start :end (+ start len))
      (+ start len)))

(defun %ascii-field (bytes start len)
  (let ((raw (map 'string #'code-char
                  (subseq bytes start (%field-end bytes start len)))))
    (string-right-trim '(#\Space) raw)))

(defun %tar-decode-name (octets)
  "OCTETS as UTF-8 (what this writer, bsdtar, GNU tar and Python write),
else ISO-8859-1, which never fails."
  (handler-case (encoding-protocol:decode octets :encoding :utf-8 :strict t)
    (encoding-protocol:encoding-error ()
      (encoding-protocol:decode octets :encoding :iso-8859-1))))

(defun %name-field (bytes start len)
  "A name field: every octet up to the first NUL, full width when there is
none. Spaces are part of the name."
  (%tar-decode-name (subseq bytes start (%field-end bytes start len))))

(defun %corrupt-archive (format format-control &rest args)
  (error 'archive-error
         :message (format nil "corrupt ~(~a~): ~?" format format-control args)))

(defun %corrupt-tar (format-control &rest args)
  (apply #'%corrupt-archive :tar format-control args))

(defun %digits-value (string radix)
  "STRING's value as unsigned digits of RADIX, or NIL when it is empty or has
anything else (a sign, a space, a letter)."
  (and (plusp (length string))
       (every (lambda (c) (digit-char-p c radix)) string)
       (parse-integer string :radix radix)))

(defun %octal-field (bytes start len)
  "The number in a numeric header field: octal digits between spaces and
NULs (empty is 0), or GNU base-256 (first octet's high bit set, two's
complement). Anything else signals ARCHIVE-ERROR."
  (if (logbitp 7 (aref bytes start))
      (let* ((bits (1- (* 8 len)))
             (value (ldb (byte bits 0)
                         (loop with n = 0
                               for i from start below (+ start len)
                               do (setf n (logior (ash n 8) (aref bytes i)))
                               finally (return n)))))
        (if (logbitp (1- bits) value)
            (- value (ash 1 bits))
            value))
      (let ((s (string-trim '(#\Space #\Nul) (%ascii-field bytes start len))))
        (if (zerop (length s))
            0
            (or (%digits-value s 8)
                (%corrupt-tar "bad numeric field ~s" s))))))

(defun %zero-block-p (bytes start)
  (loop for i from start below (+ start 512)
        always (zerop (aref bytes i))))

(defun %tar-checksum (header)
  (let ((sum 0))
    (dotimes (i 512 sum)
      (incf sum (if (<= 148 i 155) 32 (aref header i))))))

(defun %tar-join-name (prefix name)
  (cond
    ((zerop (length prefix)) name)
    ((zerop (length name)) prefix)
    (t (concatenate 'string prefix "/" name))))

(defun %parse-pax-records (data)
  "Alist (key . value-octets) of the pax records \"LEN KEY=VALUE\\n\" in DATA."
  (let ((records '())
        (pos 0)
        (end (length data)))
    (flet ((bad ()
             (%corrupt-tar "bad pax extended header record")))
      (loop while (and (< pos end) (/= 0 (aref data pos)))
            do (let* ((space (or (position 32 data :start pos :end end) (bad)))
                      (len (or (%digits-value (map 'string #'code-char
                                                   (subseq data pos space))
                                              10)
                               (bad)))
                      (rec-end (+ pos len))
                      (eq (or (and (< (1+ space) rec-end)
                                   (<= rec-end end)
                                   (position (char-code #\=) data
                                             :start (1+ space) :end rec-end))
                              (bad))))
                 (unless (= 10 (aref data (1- rec-end))) (bad))
                 (push (cons (map 'string #'code-char (subseq data (1+ space) eq))
                             (subseq data (1+ eq) (1- rec-end)))
                       records)
                 (setf pos rec-end))))
    (nreverse records)))

(defun %pax-value (records key)
  (cdr (assoc key records :test #'string=)))

(defun %tar-entry-type (typeflag name)
  "The ARCHIVE-ENTRY-TYPE of TYPEFLAG. A regular file whose NAME ends in a
slash is a directory (pre-POSIX tars, as Python tarfile reads them)."
  (case typeflag
    ((#\0 #\Nul #\7)
     (if (and (plusp (length name)) (char= (char name (1- (length name))) #\/))
         :directory
         :file))
    (#\5 :directory)
    (#\2 :symlink)
    (#\1 :hardlink)
    (t :other)))

(defun %decode-tar-header (header off pax long-name long-link limit)
  "Decode the 512-octet HEADER (not a zero block) at offset OFF.
PAX, LONG-NAME and LONG-LINK are the pending `x' records, `L' name and `K'
link name. LIMIT is the number of octets after the header, or NIL when
unknown (a stream).
Values KIND SIZE ENTRY: KIND is :ENTRY (ENTRY an ARCHIVE-ENTRY), :PAX,
:LONG-NAME, :LONG-LINK or :IGNORE (`g'); SIZE is the data size."
  (let ((sum (%tar-checksum header))
        (stored (%octal-field header 148 8)))
    (unless (= sum stored)
      (error 'archive-error
             :message (format nil "corrupt tar checksum at ~d" off))))
  (let* ((typeflag (code-char (aref header 156)))
         (pax-size (%pax-value pax "size"))
         (size (if pax-size
                   (or (%digits-value (map 'string #'code-char pax-size) 10)
                       (%corrupt-tar "bad pax size at ~d" off))
                   (%octal-field header 124 12)))
         (data-off (+ off 512)))
    (when (or (minusp size) (and limit (> size limit)))
      (%corrupt-tar "entry at ~d has size ~d, past the end of the archive or negative"
                    off size))
    (case typeflag
      (#\x (values :pax size nil))
      (#\L (values :long-name size nil))
      (#\K (values :long-link size nil))
      (#\g (values :ignore size nil))
      (t
       (let* ((posix-p (and (= (aref header 262) 0)
                            (string= "ustar" (%ascii-field header 257 6))))
              (pax-path (%pax-value pax "path"))
              (full (cond
                      (pax-path (%tar-decode-name pax-path))
                      (long-name long-name)
                      (t (%tar-join-name
                          (if posix-p (%name-field header 345 155) "")
                          (%name-field header 0 100)))))
              (mtime (let ((pax-mtime (%pax-value pax "mtime")))
                       ;; pax mtime is decimal seconds, maybe with a fraction.
                       (if pax-mtime
                           (let ((s (map 'string #'code-char pax-mtime)))
                             (or (%digits-value (subseq s 0 (or (position #\. s) (length s))) 10)
                                 (%corrupt-tar "bad pax mtime at ~d" off)))
                           (%octal-field header 136 12))))
              (type (%tar-entry-type typeflag full))
              (link (when (member type '(:symlink :hardlink))
                      (let ((pax-link (%pax-value pax "linkpath")))
                        (cond (pax-link (%tar-decode-name pax-link))
                              (long-link long-link)
                              (t (%name-field header 157 100)))))))
         (values :entry size
                 (make-instance 'archive-entry
                                :name full
                                :type type
                                :link-name link
                                :directory-p (eq type :directory)
                                :method 0
                                :uncompressed-size size
                                :compressed-size size
                                :header-offset data-off
                                :mode (%octal-field header 100 8)
                                :date (+ +unix-epoch+ mtime))))))))

(defun %tar-long-name (data start end)
  "The GNU `L' long name or `K' link name in DATA[START, END): up to the first NUL."
  (%tar-decode-name (subseq data start (%field-end data start (- end start)))))

(defun %open-tar-archive (source)
  (let* ((bytes (if (and (vectorp source) (not (stringp source)))
                    source
                    (%source-bytes source)))
         (archive (make-instance 'octets-archive :format :tar :bytes bytes))
         (entries '())
         (off 0)
         (len (length bytes))
         (pax '())          ; records of a pending pax `x' header
         (long-name nil)    ; name of a pending GNU `L' header
         (long-link nil))   ; link name of a pending GNU `K' header
    (loop
      (when (> (+ off 512) len)
        (return))
      (when (%zero-block-p bytes off)
        (return))
      (let ((data-off (+ off 512)))
        (multiple-value-bind (kind size entry)
            (%decode-tar-header (subseq bytes off data-off) off pax long-name long-link
                                (- len data-off))
          (ecase kind
            (:pax (setf pax (%parse-pax-records (subseq bytes data-off (+ data-off size)))))
            (:long-name (setf long-name (%tar-long-name bytes data-off (+ data-off size))))
            (:long-link (setf long-link (%tar-long-name bytes data-off (+ data-off size))))
            (:ignore)
            (:entry (push entry entries)
                    (setf pax '()
                          long-name nil
                          long-link nil)))
          (incf off (+ 512 (* 512 (ceiling size 512)))))))
    (setf (%octets-archive-entries archive) (nreverse entries))
    archive))

(defmethod archive-entries ((archive octets-archive))
  (copy-list (%octets-archive-entries archive)))

(defun %find-octets-entry (archive entry)
  (if (archive-entry-p entry)
      entry
      (or (find entry (%octets-archive-entries archive)
                :key #'archive-entry-name :test #'string=)
          (error 'archive-error
                 :message (format nil "~(~a~) entry not found: ~a"
                                  (archive-format archive) entry)))))

(defmethod read-entry ((archive octets-archive) entry &key max-size)
  (let ((ent (%find-octets-entry archive entry)))
    (when (archive-entry-directory-p ent)
      (error 'archive-error
             :message (format nil "not a file entry: ~a" (archive-entry-name ent))))
    (let ((off (archive-entry-header-offset ent))
          (size (archive-entry-uncompressed-size ent))
          (bytes (%octets-archive-bytes archive)))
      (when (and max-size (> size max-size))
        (error 'compression-limit-exceeded :algorithm (archive-format archive)
                                           :limit max-size))
      (when (> (+ off size) (length bytes))
        (%corrupt-archive (archive-format archive) "~a runs past the end of the archive"
                          (archive-entry-name ent)))
      (subseq bytes off (+ off size)))))

;;; Writing

(defun %utf-8-octets (string)
  (encoding-protocol:encode string :encoding :utf-8))

(defun %put-octets (vec start octets)
  (replace vec octets :start1 start))

(defun %put-octal (vec start width value)
  (let ((s (format nil "~v,'0o" (1- width) value)))
    (when (>= (length s) width)
      (error 'archive-error :message (format nil "octal field overflow: ~a" value)))
    (loop for i from 0 below (1- width)
          do (setf (aref vec (+ start i)) (char-code (char s i))))
    (setf (aref vec (+ start (1- width))) 0)))

(defun %tar-name-problem (name)
  "Why NAME (already stripped of leading slashes) cannot be a tar entry
name, or NIL."
  (cond
    ((zerop (length name)) "the name is empty")
    ((find #\Nul name) "the name contains NUL")
    ((find-if (lambda (c) (<= #xD800 (char-code c) #xDFFF)) name)
     "the name contains a surrogate code point, which UTF-8 cannot encode")))

(defun %tar-ustar-split (octets)
  "Values NAME-OCTETS PREFIX-OCTETS for a ustar header, or NIL when OCTETS
fit neither the name field nor prefix + \"/\" + name. Splits at the last
\"/\" that leaves a prefix ≤155 bytes, as GNU tar and Python do."
  (let ((n (length octets))
        (slash (char-code #\/)))
    (if (<= n +tar-name-width+)
        (values octets #())
        (let ((i (position slash octets :end (min n (1+ +tar-prefix-width+))
                                        :from-end t)))
          (when (and i (plusp i) (< 0 (- n i 1) (1+ +tar-name-width+)))
            (values (subseq octets (1+ i)) (subseq octets 0 i)))))))

(defun %tar-entry-layout (given dir-p ustar-only)
  "Values NAME-OCTETS PREFIX-OCTETS PAX-PATH for entry name GIVEN.
PAX-PATH is the full UTF-8 name when it needs a pax header, else NIL.
Signals TAR-NAME-ERROR before anything is written; the USE-VALUE restart
retries with another name."
  (loop
    (restart-case
        (let* ((name (string-left-trim "/" (string given)))
               (problem (%tar-name-problem name)))
          (unless problem
            (when (and dir-p (char/= (char name (1- (length name))) #\/))
              (setf name (concatenate 'string name "/")))
            (let ((octets (%utf-8-octets name)))
              (multiple-value-bind (base prefix) (%tar-ustar-split octets)
                (cond
                  (base (return (values base prefix nil)))
                  ((not ustar-only)
                   (return (values (%tar-name-stub octets) #() octets)))
                  (t (setf problem
                           (format nil "~:d UTF-8 bytes fit neither the ustar ~
                                        name field (100) nor prefix (155) + name"
                                   (length octets))))))))
          (error 'tar-name-error :name given :reason problem))
      (use-value (new-name)
        :report "Use another name for this entry."
        :interactive (lambda ()
                       (format *query-io* "New entry name: ")
                       (force-output *query-io*)
                       (list (read-line *query-io*)))
        (setf given new-name)))))

(defun %tar-name-stub (octets)
  "The ustar name field under a pax header: the leading ≤100 bytes, cut on
a UTF-8 character boundary. Readers without pax support see this."
  (let ((end (min (length octets) +tar-name-width+)))
    (when (< end (length octets))
      (loop while (and (plusp end) (= #b10 (ash (aref octets end) -6)))
            do (decf end)))
    (subseq octets 0 end)))

(defun %pax-record (key value-octets)
  "One pax record: \"LEN KEY=VALUE\\n\", LEN counting itself."
  (let* ((body (+ 1 (length key) 1 (length value-octets) 1))
         (len (loop for n = body then (+ body digits)
                    for digits = (length (princ-to-string n))
                    until (= (+ body digits) n)
                    finally (return n))))
    (concatenate '(vector (unsigned-byte 8))
                 (%utf-8-octets (format nil "~d ~a=" len key))
                 value-octets
                 #(10))))

(defun %push-octets (octets out)
  (buffer-protocol:builder-append out octets))

(defun %push-padding (size out)
  (buffer-protocol:builder-append
   out (make-array (mod (- 512 (mod size 512)) 512)
                   :element-type '(unsigned-byte 8) :initial-element 0)))

(defun %write-tar-header (out name prefix size typeflag mtime &optional mode)
  "Append a ustar header. NAME and PREFIX are octets that fit their fields.
MTIME is Unix seconds. MODE defaults to #o755 for a directory, #o644 otherwise."
  (let ((header (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)))
    (%put-octets header 0 name)
    (%put-octal header 100 8 (or mode (if (char= typeflag #\5) #o755 #o644)))
    (%put-octal header 108 8 0)
    (%put-octal header 116 8 0)
    (%put-octal header 124 12 size)
    (%put-octal header 136 12 mtime)
    (loop for i from 148 below 156 do (setf (aref header i) 32))
    (setf (aref header 156) (char-code typeflag))
    (%put-octets header 257 (%utf-8-octets "ustar"))
    (setf (aref header 263) (char-code #\0)
          (aref header 264) (char-code #\0))
    (%put-octets header 345 prefix)
    (let* ((sum (%tar-checksum header))
           (digits (format nil "~6,'0o" sum)))
      (loop for i from 0 below 6
            do (setf (aref header (+ 148 i)) (char-code (char digits i))))
      (setf (aref header 154) 0
            (aref header 155) 32))
    (%push-octets header out)))

(defun %write-tar-bytes (entries &key ustar-only (date +dos-epoch+))
  "ENTRIES as tar octets: (name data &key mode date). DATE (a universal
time, default 1980-01-01 00:00 as zip) is the archive-wide default that an
entry's :date overrides. USTAR-ONLY: no pax headers; a name that does not
fit ustar signals TAR-NAME-ERROR."
  (let ((out (buffer-protocol:make-octet-builder)))
    (dolist (pair entries)
      (destructuring-bind (name data &key mode ((:date entry-date) date)) pair
        (unless (typep mode '(or null (integer 0 #o7777777)))
          (error 'archive-error
                 :message (format nil "tar entry ~a: mode ~s is not an integer in [0, #o7777777]"
                                  name mode)))
        (unless (typep entry-date `(integer ,+unix-epoch+))
          (error 'archive-error
                 :message (format nil "tar entry ~a: date ~s is not a universal time from 1970 on"
                                  name entry-date)))
        (let* ((mtime (- entry-date +unix-epoch+))
               (dir-p (or (eq data :directory)
                          (let ((s (string name)))
                            (and (plusp (length s))
                                 (char= (char s (1- (length s))) #\/)))))
               (payload (cond
                          (dir-p #())
                          ((stringp data) (encoding-protocol:encode data))
                          (t (coerce data '(vector (unsigned-byte 8)))))))
          (when (> (length payload) +tar-octal-size-max+)
            (error 'archive-error
                   :message (format nil "tar entry ~a: ~:d bytes exceed the ustar size field"
                                    name (length payload))))
          (multiple-value-bind (base prefix pax-path)
              (%tar-entry-layout name dir-p ustar-only)
            (when pax-path
              (let ((records (%pax-record "path" pax-path)))
                (%write-tar-header out (%utf-8-octets "././@PaxHeader") #()
                                   (length records) #\x mtime)
                (%push-octets records out)
                (%push-padding (length records) out)))
            (%write-tar-header out base prefix (length payload) (if dir-p #\5 #\0)
                               mtime mode)
            (%push-octets payload out)
            (%push-padding (length payload) out)))))
    (buffer-protocol:builder-append        ; end of archive: two zero blocks
     out (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
    (buffer-protocol:builder-octets out)))

(defun %canonical-archive-format (format)
  (ecase format
    ((:zip) :zip)
    ((:tar :ustar) :tar)
    ((:tar.gz :tgz) :tar.gz)
    ((:tar.bz2 :tbz2 :tbz) :tar.bz2)
    ((:ar) :ar)))

(defmethod open-archive (source &key (format :zip) max-size)
  (let ((fmt (%canonical-archive-format format)))
    (flet ((inflated (algorithm)
             (decompress (%source-bytes source) :algorithm algorithm
                                                :max-output max-size)))
      (ecase fmt
        (:zip (%open-zip-archive source))
        (:tar (%open-tar-archive source))
        (:tar.gz (%open-tar-archive (inflated :gzip)))
        (:tar.bz2 (%open-tar-archive (inflated :bzip2)))
        (:ar (%open-ar-archive source))))))

(defun write-archive-bytes (entries &key (format :zip) (zip64 :auto)
                                      (method :stored) (date +dos-epoch+) long-names)
  "Build an archive as a byte vector. FORMAT :zip, :tar, :ustar, :tar.gz or
   :ar.
   ENTRIES is a list of (name string-or-octets &key date); a zip entry may
   add :method, a tar or ar entry :mode (permission bits, default #o644,
   #o755 for a directory; read back with ARCHIVE-ENTRY-MODE), an ar entry
   :uid and :gid (default 0).
   :tar.bz2 write is unsupported. Tar names are
   UTF-8: :tar adds a pax header for a name that ustar cannot hold, :ustar
   signals TAR-NAME-ERROR for it instead.
   :ar is the common ar format as dpkg-deb writes it, for .deb packages. A
   name is at most 16 UTF-8 bytes without spaces or `/', else AR-NAME-ERROR.
   Ar only: LONG-NAMES :gnu or :bsd writes names of any length, spaces
   allowed, by that ar's convention. :gnu ends every name with `/' and keeps
   those over 15 bytes in a table; :bsd puts a name over 15 bytes or with a
   space before the member's data. OPEN-ARCHIVE reads all three. Leave it NIL
   for a .deb and for names every ar reads; GNU ar keeps 15 bytes of a
   16-byte name written without it.
   DATE: a universal time read as UTC (default 1980-01-01 00:00, so output
   is deterministic), the archive-wide default an entry's :date overrides;
   ARCHIVE-ENTRY-DATE reads it back. Zip: years 1980-2107, tar and ar: 1970
   on.
   Zip only: METHOD :stored (default) or :deflate (zipfile.ZIP_DEFLATED),
   an archive-wide default too. ZIP64 :auto
   writes ZIP64 records where a size or offset reaches 4 GiB or there are
   65,535+ entries; T always; NIL signals ARCHIVE-ERROR there instead."
  (let ((fmt (%canonical-archive-format format)))
    (ecase fmt
      (:zip (%write-zip-bytes entries :zip64 zip64 :method method :date date))
      (:tar (%write-tar-bytes entries :ustar-only (eq format :ustar) :date date))
      (:tar.gz (compress (%write-tar-bytes entries :date date) :algorithm :gzip))
      (:tar.bz2
       (error 'unsupported-algorithm
              :algorithm format
              :message "write-archive-bytes: no bzip2 compressor"))
      (:ar (%write-ar-bytes entries :date date :long-names long-names)))))
