(in-package #:compression-backend-chipz)

;;; salza2 mis-encodes zero-length input; use canonical empties.
(defparameter *empty-gzip*
  (coerce #(#x1f #x8b #x08 #x00 #x00 #x00 #x00 #x00 #x00 #xff
            #x03 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00 #x00)
          '(simple-array (unsigned-byte 8) (*))))

(defparameter *empty-zlib*
  (coerce #(#x78 #x9c #x03 #x00 #x00 #x00 #x00 #x01)
          '(simple-array (unsigned-byte 8) (*))))

(defparameter *empty-deflate*
  (coerce #(#x03 #x00)
          '(simple-array (unsigned-byte 8) (*))))

(defun %chipz-format (algorithm)
  (ecase algorithm
    ((:gzip :x-gzip) 'chipz:gzip)
    ((:zlib) 'chipz:zlib)
    ((:deflate) 'chipz:deflate)))

(defun %salza-compressor (algorithm)
  (ecase algorithm
    ((:gzip :x-gzip) 'salza2:gzip-compressor)
    ((:zlib) 'salza2:zlib-compressor)
    ((:deflate) 'salza2:deflate-compressor)))

(defun %empty (algorithm)
  (ecase algorithm
    ((:gzip :x-gzip) *empty-gzip*)
    ((:zlib) *empty-zlib*)
    ((:deflate) *empty-deflate*)))

(defun %compress (algorithm data)
  (let ((octets (ensure-octets data)))
    (if (zerop (length octets))
        (%empty algorithm)
        (salza2:compress-data octets (%salza-compressor algorithm)))))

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

(defun %gzip-p (algorithm)
  (member algorithm '(:gzip :x-gzip)))

(defun %bzip2-p (algorithm)
  (member algorithm '(:bzip2 :bz2)))

(defun %octet-buffer (n)
  (make-array n :element-type '(unsigned-byte 8)))

(defclass members-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((source :initarg :source :reader %source
           :documentation "The input stream, NIL when all input is in IN.")
   (algorithm :initarg :algorithm :reader %algorithm)
   (format :initarg :format :reader %format
           :documentation "chipz:gzip or chipz:bzip2.")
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
  (let ((format (if (%gzip-p algorithm) 'chipz:gzip 'chipz:bzip2)))
    (make-instance 'members-stream
                   :algorithm algorithm
                   :format format
                   :state (chipz:make-dstate format)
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
  "How the octets of S from IN-START compare with the start of a member:
:MATCH, :PREFIX (fewer octets than the magic, all agreeing) or :MISMATCH.
gzip: 1F 8B. bzip2: \"BZh\" and a block size digit 1-9."
  (let* ((in (%in s))
         (start (%in-start s))
         (have (- (%in-end s) start))
         (gzip (eq (%format s) 'chipz:gzip))
         (size (if gzip 2 4)))
    (flet ((agrees (i)
             (let ((octet (aref in (+ start i))))
               (cond (gzip (= octet (if (zerop i) #x1f #x8b)))
                     ((< i 3) (= octet (char-code (char "BZh" i))))
                     (t (<= (char-code #\1) octet (char-code #\9)))))))
      (loop for i below (min have size)
            unless (agrees i)
              do (return :mismatch)
            finally (return (if (>= have size) :match :prefix))))))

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
  (let ((gzip (eq (%format s) 'chipz:gzip)))
    (unless (%tail-start s)
      (setf (%tail-start s) (%position s)))
    (loop
      (when gzip
        (setf (%in-start s) (or (position 0 (%in s) :start (%in-start s) :end (%in-end s)
                                                    :test #'/=)
                                (%in-end s))))
      (if (= (%in-start s) (%in-end s))
          (ecase (%fill-input s wait)
            (:ready)
            (:pending (return :pending))
            (:eof (return (%trailing-end s))))
          (ecase (%ensure-input s (if gzip 2 4) wait)
            (:pending (return :pending))
            ((:ready :eof)
             (when (eq (%magic-status s) :mismatch)
               (return (%trailing-junk s wait)))
             (setf (%tail-start s) nil
                   (%state s) (chipz:make-dstate (%format s)))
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
  (let ((s (%members-stream algorithm :octets octets))
        (result (%octet-buffer (max 8192 (* 2 (length octets)))))
        (fill 0))
    (loop while (%decode s t)
          do (let ((n (%out-end s)))
               (when (> (+ fill n) (length result))
                 (setf result (replace (%octet-buffer (max (+ fill n) (* 2 (length result))))
                                       result :end2 fill)))
               (replace result (%out s) :start1 fill :end2 n)
               (incf fill n)
               (setf (%out-start s) n)))
    (subseq result 0 fill)))

(defun %decompress (algorithm data)
  (let ((octets (ensure-octets data)))
    (%translating-chipz-errors (algorithm)
      (if (or (%gzip-p algorithm) (%bzip2-p algorithm))
          (%members-decompress algorithm octets)
          (chipz:decompress nil (%chipz-format algorithm) octets)))))

(defclass chipz-input-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((inner :initarg :inner :reader %inner)
   (algorithm :initarg :algorithm :reader %algorithm))
  (:documentation "A chipz decompressing stream whose read errors signal
COMPRESSION-ERROR."))

(defmethod stream-element-type ((s chipz-input-stream)) '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-read-byte ((s chipz-input-stream))
  (%translating-chipz-errors ((%algorithm s))
    (read-byte (%inner s) nil :eof)))

(defmethod trivial-gray-streams:stream-read-sequence
    ((s chipz-input-stream) sequence start end &key)
  (%translating-chipz-errors ((%algorithm s))
    (read-sequence sequence (%inner s) :start start :end (or end (length sequence)))))

;;; Streaming: LISTEN and STREAM-READ-AVAILABLE return what the input that is
;;; already there decodes to, so a flushed block reaches the reader before
;;; the next one arrives.

(defmethod trivial-gray-streams:stream-listen ((s chipz-input-stream))
  (%translating-chipz-errors ((%algorithm s))
    (listen (%inner s))))

(defmethod stream-read-available ((s chipz-input-stream) buffer)
  (%translating-chipz-errors ((%algorithm s))
    (chipz:read-available (%inner s) buffer)))

;;; chipz refills its input with CHIPZ:READ-AVAILABLE. Its method for streams
;;; reads a Gray stream one octet at a time; hand a whole-buffer refill to
;;; STREAM-READ-AVAILABLE, which a source with a bulk read specializes (an
;;; HTTP body, a decoder below this one).
(defmethod chipz:read-available
    ((source trivial-gray-streams:fundamental-binary-input-stream) buffer
     &key (start 0) end)
  (if (and (zerop start)
           (or (null end) (= end (length buffer))))
      (stream-read-available source buffer)
      (call-next-method)))

(defmethod close ((s chipz-input-stream) &key abort)
  (close (%inner s) :abort abort)
  (call-next-method))

(defun %decompressing-stream (algorithm input)
  (if (or (%gzip-p algorithm) (%bzip2-p algorithm))
      (%members-stream algorithm :source input)
      (make-instance 'chipz-input-stream
                     :algorithm algorithm
                     :inner (%translating-chipz-errors (algorithm)
                              (chipz:make-decompressing-stream (%chipz-format algorithm) input)))))

(macrolet ((define-chipz-codec (algorithm)
             `(progn
                (defmethod compress-using-algorithm ((algorithm (eql ,algorithm)) data &key level)
                  (declare (ignore level))
                  (%compress ,algorithm data))
                (defmethod decompress-using-algorithm ((algorithm (eql ,algorithm)) data &key)
                  (%decompress ,algorithm data))
                (defmethod make-decompressing-stream-using-algorithm
                    ((algorithm (eql ,algorithm)) input &key)
                  (%decompressing-stream ,algorithm input))
                (defmethod make-compressing-stream-using-algorithm
                    ((algorithm (eql ,algorithm)) output &key level)
                  (declare (ignore level))
                  (salza2:make-compressing-stream (%salza-compressor ,algorithm) output)))))
  (define-chipz-codec :gzip)
  (define-chipz-codec :x-gzip)
  (define-chipz-codec :zlib)
  (define-chipz-codec :deflate))

(defmethod decompress-using-algorithm ((algorithm (eql :bzip2)) data &key)
  (%decompress :bzip2 data))

(defmethod decompress-using-algorithm ((algorithm (eql :bz2)) data &key)
  (%decompress :bz2 data))

(defmethod make-decompressing-stream-using-algorithm ((algorithm (eql :bzip2)) input &key)
  (%decompressing-stream :bzip2 input))

(defmethod make-decompressing-stream-using-algorithm ((algorithm (eql :bz2)) input &key)
  (%decompressing-stream :bz2 input))

(defun use-chipz-backend ()
  (setf *compression-backend* :chipz)
  :chipz)

(use-chipz-backend)
