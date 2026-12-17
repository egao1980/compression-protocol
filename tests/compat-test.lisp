(in-package #:compression-protocol/tests)

;;; compression-protocol#35: backends published before 0.11.0 call the old
;;; internal %ENSURE-OCTETS. Remove this test with the alias, once
;;; cl-stack-brotli, cl-stack-snappy and cl-stack-zstd are published calling
;;; the exported ENSURE-OCTETS.

(deftest ensure-octets-old-name-still-answers
  (let ((octets (coerce #(1 2 3) '(simple-array (unsigned-byte 8) (*)))))
    (ok (fboundp 'compression-protocol::%ensure-octets))
    (ok (equalp octets (compression-protocol::%ensure-octets octets)))
    (ok (equalp (ensure-octets "héllo")
                (compression-protocol::%ensure-octets "héllo")))
    (ok (signals (compression-protocol::%ensure-octets 42)
                 'compression-error))))
