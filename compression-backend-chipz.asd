(defsystem "compression-backend-chipz"
  :version "0.6.2"
  :description "compression-protocol backend — chipz inflate + salza2 deflate (gzip/zlib/deflate) + bzip2 inflate"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "compression-protocol" "0.12.0") (:version "chipz" "0.8.6") "salza2"
               "trivial-gray-streams")
  :serial t
  :pathname "src/backend-chipz"
  :components ((:file "package")
               (:file "backend")))
