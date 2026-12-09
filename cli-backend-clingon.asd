(defsystem "cli-backend-clingon"
  :version "0.3.0"
  :description "Default clingon backend for cli-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "cli-protocol" "0.3.0") "clingon")
  :pathname "src/backend-clingon"
  :serial t
  :components ((:file "package")
               (:file "backend")))
