(in-package #:compression-protocol)

(define-condition compression-error (error)
  ((message :initarg :message :reader compression-error-message :initform nil)
   (algorithm :initarg :algorithm :reader compression-error-algorithm :initform nil)
   (cause :initarg :cause :reader compression-error-cause :initform nil))
  (:report (lambda (c s)
             (format s "compression error~@[ (~s)~]~@[: ~a~]"
                     (compression-error-algorithm c)
                     (compression-error-message c))))
  (:documentation "Root of compression-protocol's conditions. A backend
signals it (or a subclass) for data it cannot decode; CAUSE is the backend
library's own condition when it wraps one (chipz's DECOMPRESSION-ERROR)."))

(define-condition unsupported-algorithm (compression-error) ())

(define-condition compression-limit-exceeded (compression-error)
  ((limit :initarg :limit :reader compression-limit-exceeded-limit))
  (:report (lambda (c s)
             (format s "decompressed data~@[ (~s)~] exceeds ~:d bytes"
                     (compression-error-algorithm c)
                     (compression-limit-exceeded-limit c)))))

(defun skip-entry (&optional condition)
  "Invoke the SKIP-ENTRY restart for CONDITION, or return NIL when there is none.
MAP-ARCHIVE-STREAM offers it around COMPRESSION-LIMIT-EXCEEDED for an entry
past :MAX-SIZE: the entry's data is skipped and the walk goes on with the next."
  (let ((restart (find-restart 'skip-entry condition)))
    (when restart
      (invoke-restart restart))))

(define-condition archive-error (compression-error) ()
  (:documentation "A damaged or unsupported archive: a structure past the end
of the data, a bad signature, an entry whose CRC-32 or size does not match
its header."))

(define-condition tar-name-error (archive-error)
  ((name :initarg :name :reader tar-name-error-name)
   (reason :initarg :reason :reader tar-name-error-reason))
  (:report (lambda (c s)
             (format s "cannot write tar entry name ~s: ~a"
                     (tar-name-error-name c) (tar-name-error-reason c))))
  (:documentation "An entry name tar cannot hold: empty, with NUL or a
surrogate, or (format :ustar) too long for the name and prefix fields.
Signalled before the entry's header is written, with a USE-VALUE restart
that takes another name."))

(define-condition ar-name-error (archive-error)
  ((name :initarg :name :reader ar-name-error-name)
   (reason :initarg :reason :reader ar-name-error-reason))
  (:report (lambda (c s)
             (format s "cannot write ar member name ~s: ~a"
                     (ar-name-error-name c) (ar-name-error-reason c))))
  (:documentation "A member name ar cannot hold: empty, with `/', a control
character or a surrogate, or the name of a BSD symbol table (`__.SYMDEF');
without :LONG-NAMES also one with a space or of more than 16 UTF-8 bytes.
Signalled before anything is written, with a USE-VALUE restart that takes
another name."))

;;; Trailing data (#39): octets after the last gzip member or bzip2 stream.
;;; gzip(1) and bzip2(1) warn and carry on; so does the default here.

(defconstant +trailing-data-count-limit+ 65536
  "Most octets of trailing data a backend reads and counts: TRAILING-DATA-COUNT
stops there, so an endless source is not read to its end.")

(define-condition trailing-data (condition)
  ((algorithm :initarg :algorithm :initform nil :reader trailing-data-algorithm)
   (offset :initarg :offset :reader trailing-data-offset)
   (octets :initarg :octets :reader trailing-data-count))
  (:report (lambda (c s)
             (format s "~:d octet~:p of trailing data at offset ~:d, after the last ~
           ~@[~(~a~) ~]stream"
                     (trailing-data-count c) (trailing-data-offset c) (trailing-data-algorithm c))))
  (:documentation "Octets after the last complete stream (gzip member, bzip2
stream) that do not start another one, zero padding included. OFFSET: where
they start, counted in octets of compressed input. COUNT: how many the
backend saw, at most +TRAILING-DATA-COUNT-LIMIT+. A stream that starts (its
header, or the first octets of one, at the end) and is cut short or corrupt
is no trailing data: that signals COMPRESSION-ERROR. Bind this type to see
both kinds: TRAILING-DATA-WARNING and TRAILING-DATA-ERROR."))

(define-condition trailing-data-warning (trailing-data warning) ()
  (:documentation "Signalled with WARN by SIGNAL-TRAILING-DATA, inside a
CONTINUE restart that ignores the trailing data. Decoding then returns the
decoded data in every case but one: a handler that transfers control. No
handler: WARN prints it to *ERROR-OUTPUT*. MUFFLE-WARNING or CONTINUE: the
same data, nothing printed. A caller's HANDLER-CASE on COMPRESSION-ERROR does
not see it (this is a warning), so a caller that only catches errors gets the
data. To refuse the data: :TRAILING-DATA :ERROR, or a handler that unwinds."))

(define-condition trailing-data-error (trailing-data compression-error) ()
  (:documentation "Trailing data refused: what DECOMPRESS and
MAKE-DECOMPRESSING-STREAM signal under :TRAILING-DATA :ERROR. CAUSE is the
TRAILING-DATA-WARNING it replaces."))

(defun signal-trailing-data (algorithm offset count)
  "For backends: COUNT octets (at most +TRAILING-DATA-COUNT-LIMIT+) after the
last complete stream of ALGORITHM, starting at OFFSET in the compressed input,
do not start another stream. Warns TRAILING-DATA-WARNING inside a CONTINUE
restart. Returns NIL when decoding goes on: the backend then ends its output
as if the input had ended at OFFSET."
  (restart-case (warn 'trailing-data-warning
                      :algorithm algorithm :offset offset :octets count)
    (continue ()
      :report "Ignore the trailing data and return the decoded data."))
  nil)
