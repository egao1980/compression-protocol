(in-package #:compression-protocol)

;;; ZIP (APPNOTE): method 0 stored, method 8 deflate via COMPRESS/DECOMPRESS.

(defparameter +zip-local-sig+ #x04034b50)
(defparameter +zip-central-sig+ #x02014b50)
(defparameter +zip-eocd-sig+ #x06054b50)
(defparameter +zip64-eocd-sig+ #x06064b50)
(defparameter +zip64-locator-sig+ #x07064b50)
(defparameter +zip64-extra-id+ #x0001)

(defvar *%zip64-limit* #xFFFFFFFF
  "A size or offset at or past this needs ZIP64 (APPNOTE 4.4.8: #xFFFFFFFF
in a 4-byte field means \"see the ZIP64 extra field\"). Tests lower it to
exercise the >4 GiB paths on small archives, as Python's tests patch
zipfile.ZIP64_LIMIT.")

(defconstant +zip64-count-limit+ #xFFFF
  "An entry count at or past this needs the ZIP64 end records.")

(defclass zip-archive (archive)
  ((bytes :initarg :bytes :reader zip-archive-bytes)
   (entries :initform nil :accessor zip-archive-entry-list)))

(defun %u16 (bytes offset)
  (logior (aref bytes offset)
          (ash (aref bytes (1+ offset)) 8)))

(defun %u32 (bytes offset)
  (logior (aref bytes offset)
          (ash (aref bytes (+ offset 1)) 8)
          (ash (aref bytes (+ offset 2)) 16)
          (ash (aref bytes (+ offset 3)) 24)))

(defun %u64 (bytes offset)
  (logior (%u32 bytes offset)
          (ash (%u32 bytes (+ offset 4)) 32)))

(defun %put-le (out value width)
  "Append VALUE as WIDTH little-endian bytes to OUT, an octet builder. A
value that does not fit is a writer bug, never silently masked (#20)."
  (unless (and (integerp value) (<= 0 value) (< value (ash 1 (* 8 width))))
    (error 'archive-error
           :message (format nil "zip field overflow: ~a does not fit in ~d bytes"
                            value width)))
  (let ((bytes (make-array width :element-type '(unsigned-byte 8))))
    (dotimes (i width)
      (setf (aref bytes i) (ldb (byte 8 (* 8 i)) value)))
    (buffer-protocol:builder-append out bytes)))

(defun %put-u16 (out value) (%put-le out value 2))
(defun %put-u32 (out value) (%put-le out value 4))
(defun %put-u64 (out value) (%put-le out value 8))

(defun %read-file-bytes (pathname)
  (with-open-file (s pathname :direction :input :element-type '(unsigned-byte 8)
                     :if-does-not-exist :error)
    (let ((buf (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence buf s)
      buf)))

(defun %source-bytes (source)
  (etypecase source
    ((vector (unsigned-byte 8)) source)
    (pathname (%read-file-bytes source))
    (string (%read-file-bytes (pathname source)))
    (stream (ensure-octets source))))

(defun %zip-decode-name (bytes start len flags)
  "The entry name at START: UTF-8 when general-purpose bit 11 is set in
FLAGS (invalid UTF-8 there signals ARCHIVE-ERROR), else UTF-8 when it
decodes, else ISO-8859-1, which never fails. The zip default is CP437
(APPNOTE appendix D; Python's zipfile reads every unflagged name so), but
encoding-protocol has no CP437 yet (egao1980/encoding-protocol#4)."
  (let ((octets (subseq bytes start (+ start len))))
    (handler-case (encoding-protocol:decode octets :encoding :utf-8 :strict t)
      (encoding-protocol:encoding-error (e)
        (if (logbitp 11 flags)
            (error 'archive-error
                   :message (format nil "zip entry name is not UTF-8: ~a" e)
                   :cause e)
            (encoding-protocol:decode octets :encoding :iso-8859-1))))))

(defun %zip-need (bytes offset size what)
  "Signal ARCHIVE-ERROR unless the SIZE bytes of WHAT at OFFSET lie inside
BYTES (Python's zipfile: BadZipFile)."
  ;; One-line control string: ~ before a newline breaks on a CRLF checkout.
  (unless (<= (+ offset size) (length bytes))
    (error 'archive-error
           :message (format nil "corrupt zip: ~a runs past the end of the archive (~:d bytes at ~:d, archive ~:d bytes)"
                            what size offset (length bytes)))))

(defun %find-eocd (bytes)
  "Offset of BYTES' end-of-central-directory record, found as Python's
zipfile._EndRecData does: the last 22 bytes when they are a record with no
comment, else the LAST signature in the final 64 KiB + 22 bytes. The last
one, not the first: an archive that stores another zip uncompressed (an
OOXML package with an embedded .xlsx) holds that zip's record before its
own. No signature, or one too close to the end for a whole record, signals
ARCHIVE-ERROR (zipfile: BadZipFile)."
  (flet ((signature-p (i)
           (and (= (aref bytes i) #x50)
                (= (aref bytes (+ i 1)) #x4b)
                (= (aref bytes (+ i 2)) #x05)
                (= (aref bytes (+ i 3)) #x06))))
    (let* ((len (length bytes))
           (tail (- len 22)))
      (when (minusp tail)
        (error 'archive-error :message "not a zip archive (EOCD missing)"))
      (if (and (signature-p tail) (zerop (%u16 bytes (- len 2))))
          tail
          (let ((start (loop for i from (- len 4) downto (max 0 (- len 22 65536))
                             when (signature-p i)
                               return i)))
            (cond ((null start)
                   (error 'archive-error :message "not a zip archive (EOCD missing)"))
                  ((> start tail)
                   (error 'archive-error
                          :message "corrupt zip: end of central directory record runs past the end of the archive"))
                  (t start)))))))

(defun %zip64-end (bytes eocd)
  "(values count cd-offset) from the ZIP64 end record, when a ZIP64 locator
sits right before the EOCD at EOCD (as zipfile._EndRecData64 reads it);
else NIL."
  (let ((loc (- eocd 20)))
    (when (and (>= loc 0) (= (%u32 bytes loc) +zip64-locator-sig+))
      (let ((rec (%u64 bytes (+ loc 8))))
        (%zip-need bytes rec 56 "ZIP64 end of central directory record")
        (unless (= (%u32 bytes rec) +zip64-eocd-sig+)
          (error 'archive-error
                 :message "corrupt zip: bad ZIP64 end of central directory record"))
        (values (%u64 bytes (+ rec 32)) (%u64 bytes (+ rec 48)))))))

(defun %zip64-extra-values (bytes start len name wanted)
  "Read WANTED (a list of booleans: uncompressed size, compressed size,
offset) 8-byte values from the ZIP64 extra field (id 1) in the extra block
at START, LEN bytes. One value per true flag, in that order (APPNOTE
4.5.3). A missing or short field signals ARCHIVE-ERROR."
  (let ((pos start)
        (end (+ start len)))
    (loop while (<= (+ pos 4) end)
          do (let ((id (%u16 bytes pos))
                   (size (%u16 bytes (+ pos 2))))
               (when (= id +zip64-extra-id+)
                 (let ((need (* 8 (count t wanted))))
                   (when (or (< size need) (> (+ pos 4 size) end))
                     (error 'archive-error
                            :message (format nil "corrupt zip: short ZIP64 extra field for ~a" name)))
                   (let ((at (+ pos 4)))
                     (return-from %zip64-extra-values
                       (mapcar (lambda (w)
                                 (when w
                                   (prog1 (%u64 bytes at) (incf at 8))))
                               wanted)))))
               (incf pos (+ 4 size))))
    (error 'archive-error
           :message (format nil "corrupt zip: ZIP64 marker without a ZIP64 extra field: ~a" name))))

(defun %load-central-directory (archive)
  "Read ARCHIVE's central directory into its entry list. ZIP64 end records
and extra fields are read (APPNOTE 4.3.14, 4.5.3). A record that runs past
the end of the data, a bad signature or a ZIP64 marker (#xFFFFFFFF size or
offset) without its extra field signals ARCHIVE-ERROR."
  (let* ((bytes (zip-archive-bytes archive))
         (eocd (%find-eocd bytes))
         (count (%u16 bytes (+ eocd 10)))
         (cd-offset (%u32 bytes (+ eocd 16)))
         (entries '()))
    (multiple-value-bind (count64 cd-offset64) (%zip64-end bytes eocd)
      (when count64
        (setf count count64
              cd-offset cd-offset64)))
    (let ((off cd-offset))
      (dotimes (_ count)
        (%zip-need bytes off 46 "central directory entry")
        (unless (= (%u32 bytes off) +zip-central-sig+)
          (error 'archive-error :message "corrupt zip central directory"))
        (let* ((flags (%u16 bytes (+ off 8)))
               (method (%u16 bytes (+ off 10)))
               (dos-time (%u16 bytes (+ off 12)))
               (dos-date (%u16 bytes (+ off 14)))
               (crc (%u32 bytes (+ off 16)))
               (comp (%u32 bytes (+ off 20)))
               (uncomp (%u32 bytes (+ off 24)))
               (name-len (%u16 bytes (+ off 28)))
               (extra-len (%u16 bytes (+ off 30)))
               (comment-len (%u16 bytes (+ off 32)))
               (local-off (%u32 bytes (+ off 42)))
               (name (progn
                       (%zip-need bytes (+ off 46) (+ name-len extra-len comment-len)
                                  "central directory entry")
                       (%zip-decode-name bytes (+ off 46) name-len flags)))
               (dir-p (and (plusp (length name))
                           (char= (char name (1- (length name))) #\/))))
          (let ((wanted (list (= uncomp #xffffffff) (= comp #xffffffff)
                              (= local-off #xffffffff))))
            (when (some #'identity wanted)
              (destructuring-bind (u c o)
                  (%zip64-extra-values bytes (+ off 46 name-len) extra-len name wanted)
                (setf uncomp (or u uncomp)
                      comp (or c comp)
                      local-off (or o local-off)))))
          (push (make-instance 'archive-entry
                               :name name
                               :directory-p dir-p
                               :method method
                               :crc crc
                               :compressed-size comp
                               :uncompressed-size uncomp
                               :dos-date dos-date
                               :dos-time dos-time
                               :header-offset local-off)
                entries)
          (incf off (+ 46 name-len extra-len comment-len)))))
    (setf (zip-archive-entry-list archive) (nreverse entries))))

(defun %open-zip-archive (source)
  (let ((archive (make-instance 'zip-archive
                                :format :zip
                                :bytes (%source-bytes source))))
    (%load-central-directory archive)
    archive))

(defmethod archive-entries ((archive zip-archive))
  (copy-list (zip-archive-entry-list archive)))

(defun %find-entry (archive entry)
  (if (archive-entry-p entry)
      entry
      (or (find entry (zip-archive-entry-list archive) :key #'archive-entry-name :test #'string=)
          (let ((slash (concatenate 'string (string-left-trim "/" entry) "/")))
            (find slash (zip-archive-entry-list archive) :key #'archive-entry-name :test #'string=))
          (error 'archive-error :message (format nil "zip entry not found: ~a" entry)))))

(defun %check-zip-entry (entry data)
  "DATA, the bytes read for ENTRY, when their length and CRC-32 match the
central directory. Otherwise ARCHIVE-ERROR, as Python's zipfile raises
BadZipFile (\"Bad CRC-32\"); its CONTINUE restart returns DATA anyway."
  (let ((name (archive-entry-name entry))
        (size (archive-entry-uncompressed-size entry))
        (crc (archive-entry-crc entry)))
    (flet ((bad (message)
             (restart-case (error 'archive-error :message message)
               (continue ()
                 :report "Use the entry's bytes anyway"
                 (return-from %check-zip-entry data)))))
      (cond ((/= (length data) size)
             (bad (format nil "zip entry ~a is ~:d bytes, its header says ~:d"
                          name (length data) size)))
            ((/= (crc32 data) crc)
             (bad (format nil "bad CRC-32 for zip entry ~a: #x~8,'0x, header #x~8,'0x"
                          name (crc32 data) crc))))
      data)))

(defmethod read-entry ((archive zip-archive) entry &key max-size)
  (let* ((ent (%find-entry archive entry))
         (name (archive-entry-name ent))
         (bytes (zip-archive-bytes archive))
         (off (archive-entry-header-offset ent))
         (method (archive-entry-method ent)))
    (when (archive-entry-directory-p ent)
      (error 'archive-error :message (format nil "not a file entry: ~a" name)))
    (%zip-need bytes off 30 (format nil "local header of ~a" name))
    (unless (= (%u32 bytes off) +zip-local-sig+)
      (error 'archive-error :message (format nil "corrupt zip local header: ~a" name)))
    (unless (member method '(0 8))
      (error 'archive-error :message (format nil "unsupported zip method ~A" method)))
    (when (and max-size
               (> (max (archive-entry-uncompressed-size ent)
                       (if (= method 0) (archive-entry-compressed-size ent) 0))
                  max-size))
      (error 'compression-limit-exceeded :algorithm :zip :limit max-size))
    (let* ((name-len (%u16 bytes (+ off 26)))
           (extra-len (%u16 bytes (+ off 28)))
           (data-off (+ off 30 name-len extra-len))
           (comp-size (archive-entry-compressed-size ent))
           (comp (progn (%zip-need bytes data-off comp-size (format nil "data of ~a" name))
                   (subseq bytes data-off (+ data-off comp-size)))))
      (%check-zip-entry
       ent
       (cond ((= method 0) comp)
             ;; MAX-SIZE bounds the inflated bytes themselves, so a header
             ;; that understates them cannot inflate a bomb into memory.
             (max-size (decompress comp :algorithm :deflate :max-output max-size))
             (t (decompress comp :algorithm :deflate)))))))

(defun %zip64-extra (values)
  "ZIP64 extended information extra field (id 1) holding VALUES, 8 bytes each."
  (let ((out (buffer-protocol:make-octet-builder 64)))
    (%put-u16 out +zip64-extra-id+)
    (%put-u16 out (* 8 (length values)))
    (dolist (v values) (%put-u64 out v))
    (buffer-protocol:builder-octets out)))

(defun %zip64-needed (zip64 what value limit)
  "T when VALUE needs a ZIP64 field: always for ZIP64 T, at LIMIT or past it
for :AUTO. ZIP64 NIL signals ARCHIVE-ERROR there instead (Python's
zipfile, allowZip64=False: LargeZipFile)."
  (cond ((eq zip64 t) t)
        ((< value limit) nil)
        ((null zip64)
         (error 'archive-error
                :message (format nil "zip ~a ~:d needs ZIP64, which :zip64 nil forbids"
                                 what value)))
        (t t)))

(defconstant +dos-epoch+ (encode-universal-time 0 0 0 1 1 1980 0)
  "1980-01-01 00:00 UTC, the earliest DOS date (zipfile's default).")

(defun %dos-date-time (date name)
  "(values dos-date dos-time) for DATE, a universal time read as UTC. DOS
time keeps even seconds (odd ones round down, as in zipfile). Years
outside 1980-2107 signal ARCHIVE-ERROR (zipfile: ValueError)."
  (check-type date (integer 0))
  (multiple-value-bind (s mi h d mo y) (decode-universal-time date 0)
    (unless (<= 1980 y 2107)
      (error 'archive-error
             :message (format nil "zip entry ~a: year ~d is outside 1980-2107" name y)))
    (values (logior (ash (- y 1980) 9) (ash mo 5) d)
            (logior (ash h 11) (ash mi 5) (floor s 2)))))

(defun archive-entry-date (entry)
  "ENTRY's modification time as a universal time (UTC): a tar entry's mtime,
a zip entry's DOS date and time, or NIL when those are not a valid date
(e.g. zero, as zip writers before 0.10.0 left them)."
  (or (slot-value entry 'date)
      (let ((date (archive-entry-dos-date entry))
            (time (archive-entry-dos-time entry)))
        (ignore-errors
          (encode-universal-time (min 59 (* 2 (ldb (byte 5 0) time)))
                                 (ldb (byte 6 5) time)
                                 (ldb (byte 5 11) time)
                                 (ldb (byte 5 0) date)
                                 (ldb (byte 4 5) date)
                                 (+ 1980 (ldb (byte 7 9) date))
                                 0)))))

(defun %zip-method-code (method name)
  (case method
    (:stored 0)
    (:deflate 8)
    (t (error 'archive-error
              :message (format nil "zip entry ~a: unsupported method ~s (:stored or :deflate)"
                               name method)))))

(defun %write-zip-bytes (entries &key (zip64 :auto) (method :stored) (date +dos-epoch+))
  "Build a ZIP as a byte vector.
   ENTRIES is a list of (name string-or-octets &key method date).
   METHOD (:STORED, method 0, or :DEFLATE, method 8 through the deflate
   backend, as zipfile.ZIP_DEFLATED) and DATE (a universal time, read as
   UTC) are the archive-wide defaults; an entry's own keys override them.
   The default date is 1980-01-01 00:00, so output is deterministic.
   ZIP64 :AUTO (default) writes ZIP64 extra fields and end records only where
   a size or offset reaches 4 GiB or the entry count 65,535 (as Python's
   zipfile). T writes them for every entry. NIL signals ARCHIVE-ERROR where
   ZIP64 would be needed."
  (check-type zip64 (member :auto t nil))
  (let ((out (buffer-protocol:make-octet-builder))
        (limit *%zip64-limit*)
        (centrals '()))
    (dolist (entry entries)
      (destructuring-bind (name data &key ((:method entry-method) method)
                                          ((:date entry-date) date))
          entry
        (let* ((name (string-left-trim "/" (string name)))
               (name-octets (encoding-protocol:encode name :encoding :utf-8))
               ;; APPNOTE 4.4.4 bit 11: the name is UTF-8 (unset = CP437).
               (flags (if (every (lambda (c) (< (char-code c) 128)) name) 0 #x800))
               (code (%zip-method-code entry-method name))
               (payload (if (stringp data)
                            (encoding-protocol:encode data)
                            (coerce data '(vector (unsigned-byte 8)))))
               (size (length payload))
               (crc (crc32 payload))
               (body (if (= code 8) (compress payload :algorithm :deflate) payload))
               (csize (length body))
               (local-off (buffer-protocol:builder-length out)))
          (when (> (length name-octets) #xFFFF)
            (error 'archive-error
                   :message (format nil "zip entry name is ~:d bytes; the limit is 65,535"
                                    (length name-octets))))
          (multiple-value-bind (dos-date dos-time) (%dos-date-time entry-date name)
            ;; Local header: both sizes in the extra field, or neither (4.5.3).
            (let* ((big (or (%zip64-needed zip64 "entry size" size limit)
                            (%zip64-needed zip64 "entry compressed size" csize limit)))
                   (extra (if big (%zip64-extra (list size csize)) #())))
              (%put-u32 out +zip-local-sig+)
              (%put-u16 out (if big 45 20))
              (%put-u16 out flags)
              (%put-u16 out code)
              (%put-u16 out dos-time) (%put-u16 out dos-date)
              (%put-u32 out crc)
              (%put-u32 out (if big #xffffffff csize))
              (%put-u32 out (if big #xffffffff size))
              (%put-u16 out (length name-octets))
              (%put-u16 out (length extra))
              (buffer-protocol:builder-append out name-octets)
              (buffer-protocol:builder-append out extra))
            (buffer-protocol:builder-append out body)
            (push (list name-octets flags code dos-time dos-date crc size csize local-off)
                  centrals)))))
    (setf centrals (nreverse centrals))
    (let ((cd-off (buffer-protocol:builder-length out))
          (count (length centrals)))
      (dolist (c centrals)
        (destructuring-bind (name-octets flags code dos-time dos-date crc size csize local-off) c
          ;; Central header: only the fields that overflow go in the extra
          ;; field, in the order uncompressed, compressed, offset (4.5.3).
          (let* ((big-size (%zip64-needed zip64 "entry size" size limit))
                 (big-csize (%zip64-needed zip64 "entry compressed size" csize limit))
                 (big-off (%zip64-needed zip64 "entry offset" local-off limit))
                 (extra (if (or big-size big-csize big-off)
                            (%zip64-extra (append (and big-size (list size))
                                                  (and big-csize (list csize))
                                                  (and big-off (list local-off))))
                            #()))
                 (version (if (or big-size big-csize big-off) 45 20)))
            (%put-u32 out +zip-central-sig+)
            (%put-u16 out version) (%put-u16 out version)
            (%put-u16 out flags) (%put-u16 out code)
            (%put-u16 out dos-time) (%put-u16 out dos-date)
            (%put-u32 out crc)
            (%put-u32 out (if big-csize #xffffffff csize))
            (%put-u32 out (if big-size #xffffffff size))
            (%put-u16 out (length name-octets))
            (%put-u16 out (length extra)) (%put-u16 out 0)
            (%put-u16 out 0) (%put-u16 out 0)
            (%put-u32 out 0)
            (%put-u32 out (if big-off #xffffffff local-off))
            (buffer-protocol:builder-append out name-octets)
            (buffer-protocol:builder-append out extra))))
      (let* ((cd-size (- (buffer-protocol:builder-length out) cd-off))
             (big-count (%zip64-needed zip64 "entry count" count +zip64-count-limit+))
             (big-size (%zip64-needed zip64 "central directory size" cd-size limit))
             (big-off (%zip64-needed zip64 "central directory offset" cd-off limit)))
        (when (or big-count big-size big-off)
          (let ((rec (buffer-protocol:builder-length out)))
            ;; ZIP64 end of central directory record (4.3.14) + locator (4.3.15).
            (%put-u32 out +zip64-eocd-sig+)
            (%put-u64 out 44)
            (%put-u16 out 45) (%put-u16 out 45)
            (%put-u32 out 0) (%put-u32 out 0)
            (%put-u64 out count) (%put-u64 out count)
            (%put-u64 out cd-size)
            (%put-u64 out cd-off)
            (%put-u32 out +zip64-locator-sig+)
            (%put-u32 out 0)
            (%put-u64 out rec)
            (%put-u32 out 1)))
        (%put-u32 out +zip-eocd-sig+)
        (%put-u16 out 0) (%put-u16 out 0)
        (%put-u16 out (if big-count #xffff count))
        (%put-u16 out (if big-count #xffff count))
        (%put-u32 out (if big-size #xffffffff cd-size))
        (%put-u32 out (if big-off #xffffffff cd-off))
        (%put-u16 out 0)))
    (buffer-protocol:builder-octets out)))
