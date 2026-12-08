(defsystem "cli-backend-adopt"
  :version "0.2.0"
  :description "Alternate adopt backend for cli-protocol"
  :author "egao1980"
  :license "MIT"
  :depends-on ((:version "cli-protocol" "0.3.0") "adopt")
  :pathname "src/backend-adopt"
  :serial t
  :components ((:file "package")
               (:file "backend")))
