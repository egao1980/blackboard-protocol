(defsystem "capability-protocol"
  :version "0.6.0"
  :description "CLOS capability protocol: defcapability / defcatalogue + policy interceptors"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "blackboard-protocol" "0.5.0")
               (:version "policy-protocol" "0.5.0")
               (:version "logic-protocol" "0.6.0")
               (:version "logic-backend-datalog" "0.6.0"))
  :serial t
  :pathname "capability"
  :components ((:file "package")
               (:file "conditions")
               (:file "protocol")
               (:file "policy")
               (:file "decision-policy")
               (:file "macros")
               (:file "domains"))
  :in-order-to ((test-op (test-op "capability-protocol/tests"))))

(defsystem "capability-protocol/tests"
  :depends-on ("capability-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "capability-package")
               (:file "capability-test")
               (:file "policy-test")
               (:file "refusal-test")
               (:file "threshold-policy-test")
               (:file "demo-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
