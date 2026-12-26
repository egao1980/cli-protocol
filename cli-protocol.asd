(defsystem "cli-protocol"
  :version "0.8.1"
  :description "CLOS CLI parse/run protocol for cl-stack (POSIX ∪ PowerShell ∪ CMD argv)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("uiop" "process-protocol")
  :properties (:cl-repo (:ci (:with ("cli-backend-clingon" "cli-backend-adopt"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "closest-name")
               (:file "normalize")
               (:file "protocol")
               (:file "completion")
               (:file "dynamic-completion"))
  :in-order-to ((test-op (test-op "cli-protocol/tests"))))

(defsystem "cli-protocol/tests"
  :depends-on ("cli-protocol" "cli-backend-clingon" "cli-backend-adopt" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "normalize-test")
               (:file "closest-name-test")
               (:file "clingon-test")
               (:file "adopt-test")
               (:file "backend-contract-test")
               (:file "completion-test")
               (:file "dynamic-completion-test")
               (:file "completion-restart-test")
               (:file "completion-model-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
