(in-package #:compression-backend-chipz)

;;; What the backend knows about one algorithm: a CHIPZ-CODEC, declared by
;;; DEFINE-CHIPZ-CODEC at the end of this file.

(defclass chipz-codec ()
  ((name :initarg :name :reader %codec-name)
   (inflate :initarg :inflate :reader %codec-inflate
            :documentation "chipz decompression format.")
   (deflate :initarg :deflate :initform nil :reader %codec-deflate
     :documentation "salza2 compressor class, NIL for inflate only.")
   (empty :initarg :empty :initform nil :reader %codec-empty
          :documentation "Encoding of no data (salza2 mis-encodes zero-length input).")
   (members :initarg :members :initform nil :reader %codec-members-p
            :documentation "True: a file holds several members or streams end to end.")
   (magic :initarg :magic :initform '() :reader %codec-magic
          :documentation "The first octets of a member, each an octet or (LOW . HIGH).")
   (skip-zero-padding :initarg :skip-zero-padding :initform nil
                      :reader %codec-skip-zero-padding-p
                      :documentation "True: zero octets between members are skipped.")))

(defvar *codecs* (make-hash-table)
  "Algorithm keyword (aliases too) → its CHIPZ-CODEC.")

(defun %codec (algorithm)
  (or (gethash algorithm *codecs*)
      (error "compression-backend-chipz: no codec ~s" algorithm)))

(defun %magic-octets (magic)
  "MAGIC as written in DEFINE-CHIPZ-CODEC (octets, strings, characters and
(LOW . HIGH) ranges of either) as a list of octets and octet ranges."
  (flet ((octet (x) (if (characterp x) (char-code x) x)))
    (loop for m in magic
          append (cond ((stringp m) (map 'list #'char-code m))
                       ((consp m) (list (cons (octet (car m)) (octet (cdr m)))))
                       (t (list (octet m)))))))

(defun %compress (codec data)
  (let ((octets (ensure-octets data)))
    (if (zerop (length octets))
        (%codec-empty codec)
        (salza2:compress-data octets (%codec-deflate codec)))))

;;; Data chipz cannot decode signals COMPRESSION-ERROR with chipz's own
;;; condition as its CAUSE, so callers handle one protocol type (Python:
;;; zlib.error / OSError). chipz signals CHIPZ-ERROR subclasses for every
;;; decode failure it detects.

(defun %corrupt (algorithm condition)
  (error 'compression-error
         :algorithm algorithm
         :message (format nil "corrupt ~(~a~) data: ~a" algorithm condition)
         :cause condition))

(defmacro %translating-chipz-errors ((algorithm) &body body)
  `(handler-case (progn ,@body)
     (chipz:chipz-error (c) (%corrupt ,algorithm c))))

;;; gzip and bzip2: every member or stream (RFC 1952 2.2: `cat a.gz b.gz',
;;; bgzip; pbzip2, `cat a.bz2 b.bz2'). chipz decodes one and stops, so the
;;; members stream drives a chipz dstate over its own input buffer, where
;;; the octets after a member are still at hand. After a member, octets
;;; that start with the format's magic (or are the first octets of it, at
;;; the end) start a member, so a cut or corrupt one signals. gzip: zero
;;; padding before another member is skipped, as Python's gzip does. Other
;;; octets are trailing data (#39): SIGNAL-TRAILING-DATA, then the end, as
;;; gzip(1) and bzip2(1) warn and carry on.

(defun %octet-buffer (n)
  (make-array n :element-type '(unsigned-byte 8)))

(defclass members-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((source :initarg :source :reader %source
           :documentation "The input stream, NIL when all input is in IN.")
   (algorithm :initarg :algorithm :reader %algorithm)
   (codec :initarg :codec :reader %stream-codec)
   (state :initarg :state :accessor %state)
   (in :initarg :in :reader %in)
   (in-start :initform 0 :accessor %in-start)
   (in-end :initarg :in-end :accessor %in-end)
   (base :initform 0 :accessor %base
         :documentation "Offset in the whole input of the first octet of IN.")
   (tail-start :initform nil :accessor %tail-start
               :documentation "Offset where the octets after the last member start,
while they are being looked at.")
   (out :initform (%octet-buffer 8192) :reader %out)
   (out-start :initform 0 :accessor %out-start)
   (out-end :initform 0 :accessor %out-end)
   (ended :initform nil :accessor %ended))
  (:documentation "Decoded octets of every gzip member or bzip2 stream in SOURCE (or IN)."))

(defun %members-stream (algorithm &key source octets)
  (let ((codec (%codec algorithm)))
    (make-instance 'members-stream
                   :algorithm algorithm
                   :codec codec
                   :state (chipz:make-dstate (%codec-inflate codec))
                   :source source
                   :in (or octets (%octet-buffer 8192))
                   :in-end (if octets (length octets) 0))))

(defun %member-done-p (state)
  (handler-case (chipz:finish-dstate state)
    (chipz:premature-end-of-stream () nil)))

(defun %fill-input (s wait)
  "Refill the empty input buffer of S. WAIT false: only from input the source
has ready. Return :READY, :PENDING (nothing ready, WAIT false) or :EOF."
  (let ((source (%source s)))
    (cond ((null source) :eof)
          ((and (not wait) (not (octets-ready-p source))) :pending)
          (t (let ((n (stream-read-available source (%in s))))
               (incf (%base s) (%in-end s))
               (setf (%in-start s) 0
                     (%in-end s) n)
               (if (zerop n) :eof :ready))))))

(defun %position (s)
  "Offset in the whole input of the next octet S decodes."
  (+ (%base s) (%in-start s)))

(defun %ensure-input (s n wait)
  "Make the input buffer of S hold N octets from IN-START, reading more from
the source. :READY, :PENDING (WAIT false, nothing ready) or :EOF (the input
ends first; what there is stays)."
  (let ((source (%source s)))
    (loop while (< (- (%in-end s) (%in-start s)) n)
          do (cond ((null source) (return :eof))
                   ((and (not wait) (not (octets-ready-p source))) (return :pending))
                   (t (let* ((in (%in s))
                             (start (%in-start s))
                             (have (- (%in-end s) start)))
                        (replace in in :start2 start :end2 (%in-end s))
                        (incf (%base s) start)
                        (setf (%in-start s) 0
                              (%in-end s) have)
                        (let* ((more (%octet-buffer (- (length in) have)))
                               (k (stream-read-available source more)))
                          (when (zerop k)
                            (return :eof))
                          (replace in more :start1 have :end2 k)
                          (incf (%in-end s) k)))))
          finally (return :ready))))

(defun %magic-status (s)
  "How the octets of S from IN-START compare with the start of a member (the
codec's magic): :MATCH, :PREFIX (fewer octets than the magic, all agreeing)
or :MISMATCH."
  (let* ((in (%in s))
         (start (%in-start s))
         (have (- (%in-end s) start))
         (magic (%codec-magic (%stream-codec s))))
    (loop for expected in magic
          for i from 0 below have
          for octet = (aref in (+ start i))
          unless (if (consp expected)
                     (<= (car expected) octet (cdr expected))
                     (= expected octet))
            do (return :mismatch)
          finally (return (if (>= have (length magic)) :match :prefix)))))

(defun %trailing-end (s)
  "End S after its last member: signal the octets from TAIL-START to here, if
any, as trailing data. Return :END."
  (let ((count (- (%position s) (%tail-start s))))
    (when (plusp count)
      (signal-trailing-data (%algorithm s) (%tail-start s)
                            (min count +trailing-data-count-limit+))))
  (setf (%tail-start s) nil)
  :end)

(defun %trailing-junk (s wait)
  "The octets of S from TAIL-START start no member: count them, reading at
most +TRAILING-DATA-COUNT-LIMIT+, then %TRAILING-END. :PENDING when WAIT is
false and they come from a source: only a blocking read counts them."
  (if (and (%source s) (not wait))
      :pending
      (loop
        (setf (%in-start s) (%in-end s))
        (when (or (>= (- (%position s) (%tail-start s)) +trailing-data-count-limit+)
                  (eq (%fill-input s t) :eof))
          (return (%trailing-end s))))))

(defun %next-member (s wait)
  "After a member of S ends: :MEMBER when another starts (S has a fresh
state), :END when the input ends (trailing data signalled), :PENDING (WAIT
false) when that needs input not ready yet."
  (let ((codec (%stream-codec s)))
    (unless (%tail-start s)
      (setf (%tail-start s) (%position s)))
    ;; zlib and raw deflate each carry one stream, even if another
    ;; compressed stream follows. Count all remaining octets as a suffix.
    (unless (%codec-members-p codec)
      (return-from %next-member (%trailing-junk s wait)))
    (loop
      (when (%codec-skip-zero-padding-p codec)
        (setf (%in-start s) (or (position 0 (%in s) :start (%in-start s) :end (%in-end s)
                                                    :test #'/=)
                                (%in-end s))))
      (if (= (%in-start s) (%in-end s))
          (ecase (%fill-input s wait)
            (:ready)
            (:pending (return :pending))
            (:eof (return (%trailing-end s))))
          (ecase (%ensure-input s (length (%codec-magic codec)) wait)
            (:pending (return :pending))
            ((:ready :eof)
             (when (eq (%magic-status s) :mismatch)
               (return (%trailing-junk s wait)))
             (setf (%tail-start s) nil
                   (%state s) (chipz:make-dstate (%codec-inflate codec)))
             (return :member)))))))

(defun %decode (s wait)
  "Decode into the empty output buffer of S. True when it holds octets now;
false at the end of the last member, or with WAIT false when no input is
ready. A member cut short signals chipz's PREMATURE-END-OF-STREAM."
  (loop
    (when (%ended s)
      (return nil))
    (if (%member-done-p (%state s))
        (ecase (%next-member s wait)
          (:member)
          (:pending (return nil))
          (:end (setf (%ended s) t)
                (return nil)))
        (progn
          (when (= (%in-start s) (%in-end s))
            (ecase (%fill-input s wait)
              (:ready)
              (:pending (return nil))
              (:eof (chipz:finish-dstate (%state s))
                    (setf (%ended s) t)
                    (return nil))))
          (multiple-value-bind (consumed produced)
              (chipz:decompress (%out s) (%state s) (%in s)
                                :input-start (%in-start s) :input-end (%in-end s))
            (incf (%in-start s) consumed)
            (setf (%out-start s) 0
                  (%out-end s) produced)
            (cond ((plusp produced) (return t))
                  ((zerop consumed)
                   ;; Input there and no progress: an error unless the member ended.
                   (chipz:finish-dstate (%state s)))))))))

(defun %out-ready-p (s)
  (< (%out-start s) (%out-end s)))

(defun %take-output (s sequence start end)
  "Copy decoded octets of S into SEQUENCE from START; return the new START."
  (let ((n (min (- end start) (- (%out-end s) (%out-start s)))))
    (replace sequence (%out s) :start1 start :start2 (%out-start s) :end2 (+ (%out-start s) n))
    (incf (%out-start s) n)
    (+ start n)))

(defmethod stream-element-type ((s members-stream)) '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((s members-stream))
  (%translating-chipz-errors ((%algorithm s))
    (loop
      (when (%out-ready-p s)
        (return (prog1 (aref (%out s) (%out-start s))
                  (incf (%out-start s)))))
      (unless (%decode s t)
        (return :eof)))))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s members-stream) sequence start end &key)
  (let ((end (or end (length sequence))))
    (%translating-chipz-errors ((%algorithm s))
      (loop while (< start end)
            do (if (%out-ready-p s)
                   (setf start (%take-output s sequence start end))
                   (unless (%decode s t)
                     (loop-finish))))
      start)))

(defmethod trivial-gray-streams:stream-listen ((s members-stream))
  (%translating-chipz-errors ((%algorithm s))
    (or (%out-ready-p s)
        (%decode s nil))))

(defmethod stream-read-available ((s members-stream) buffer)
  (let ((end (length buffer)))
    (%translating-chipz-errors ((%algorithm s))
      (if (or (zerop end)
              (not (or (%out-ready-p s) (%decode s t))))
          0
          (loop with start = 0
                do (setf start (%take-output s buffer start end))
                until (or (= start end)
                          (not (%decode s nil)))
                finally (return start))))))

(defmethod close ((s members-stream) &key abort)
  (when (%source s)
    (close (%source s) :abort abort))
  (call-next-method))

(defun %members-decompress (algorithm octets)
  (ensure-octets (%members-stream algorithm :octets octets)))

;;; Streaming: LISTEN and STREAM-READ-AVAILABLE return what the input that is
;;; already there decodes to, so a flushed block reaches the reader before
;;; the next one arrives.

(defmacro define-chipz-codec (name (&key aliases)
                              &key inflate deflate empty members magic skip-zero-padding)
  "Declare algorithm NAME (and ALIASES): chipz format INFLATE decodes it;
DEFLATE, a salza2 compressor class, encodes it (EMPTY: the encoding of no
data). MEMBERS: a file holds several members end to end, each starting
with MAGIC (octets, strings, characters, (LOW . HIGH) ranges);
SKIP-ZERO-PADDING: zero octets between them are skipped. Defines the
protocol's *-USING-ALGORITHM methods for NAME and each alias."
  `(progn
     (let ((codec (make-instance 'chipz-codec
                                 :name ,name :inflate ',inflate :deflate ',deflate
                                 :empty ,(and empty
                                              `(coerce ,empty '(simple-array (unsigned-byte 8) (*))))
                                 :members ,members :magic (%magic-octets ',magic)
                                 :skip-zero-padding ,skip-zero-padding)))
       (dolist (algorithm '(,name ,@aliases))
         (setf (gethash algorithm *codecs*) codec)))
     ,@(loop for algorithm in (cons name aliases)
             append `((defmethod decompress-using-algorithm
                          ((algorithm (eql ,algorithm)) data &key)
                        (%translating-chipz-errors (algorithm)
                          (%members-decompress algorithm (ensure-octets data))))
                      (defmethod make-decompressing-stream-using-algorithm
                          ((algorithm (eql ,algorithm)) input &key)
                        (%members-stream algorithm :source input))
                      ,@(when deflate
                          `((defmethod compress-using-algorithm
                                ((algorithm (eql ,algorithm)) data &key level)
                              (declare (ignore level))
                              (%compress (%codec algorithm) data))
                            (defmethod make-compressing-stream-using-algorithm
                                ((algorithm (eql ,algorithm)) output &key level)
                              (declare (ignore level))
                              (salza2:make-compressing-stream ',deflate output))))))
     ,name))

(define-chipz-codec :gzip (:aliases (:x-gzip))
  :inflate chipz:gzip :deflate salza2:gzip-compressor
  :empty #(#x1f #x8b #x08 #x00 #x00 #x00 #x00 #x00 #x00 #xff
           #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)
  :members t :magic (#x1f #x8b) :skip-zero-padding t)

(define-chipz-codec :zlib ()
  :inflate chipz:zlib :deflate salza2:zlib-compressor
  :empty #(#x78 #x9c #x03 #x00 #x00 #x00 #x00 #x01))

(define-chipz-codec :deflate ()
  :inflate chipz:deflate :deflate salza2:deflate-compressor
  :empty #(#x03 #x00))

;;; bzip2: "BZh" and a block size digit 1-9.
(define-chipz-codec :bzip2 (:aliases (:bz2))
  :inflate chipz:bzip2 :members t :magic ("BZh" (#\1 . #\9)))

(defun use-chipz-backend ()
  (setf *compression-backend* :chipz)
  :chipz)

(use-chipz-backend)
