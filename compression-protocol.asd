(defsystem "compression-protocol"
  :version "0.17.0"
  :description "CLOS compression codecs + zip/tar/ar archive protocol for cl-stack"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("encoding-protocol" (:version "buffer-protocol" "0.5.0") "trivial-gray-streams")
  :properties (:cl-repo (:ci (:with ("compression-backend-chipz"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "read-available")
               (:file "protocol")
               (:file "crc32")
               (:file "zip")
               (:file "tar")
               (:file "tar-stream")
               (:file "ar"))
  :in-order-to ((test-op (test-op "compression-protocol/tests"))))

(defsystem "compression-protocol/testing"
  :description "Test helpers for streaming decoders: a paced source and sync-flushed fixtures"
  :depends-on ("compression-protocol" "trivial-gray-streams")
  :pathname "testing"
  :components ((:file "paced-source")))

(defsystem "compression-protocol/tests"
  :depends-on ("compression-protocol" "compression-protocol/testing" "compression-backend-chipz" "buffer-protocol" "trivial-gray-streams" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "codec-test")
               (:file "streaming-test")
               (:file "zip-test")
               (:file "tar-test")
               (:file "tar-stream-test")
               (:file "ar-test")
               (:file "zip64-test")
               (:file "zip-deflate-test")
               (:file "damaged-stream-test")
               (:file "hardening-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
