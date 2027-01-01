(defsystem "blackboard-protocol"
  :version "0.9.0"
  :description "AI-agnostic KSAR blackboard + COW workspaces for cl-stack"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("bordeaux-threads")
  :properties (:cl-repo
               (:provides ("blackboard-protocol" "capability-protocol")
                :ci (:with ("capability-protocol"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "blackboard")
               (:file "workspace")
               (:file "ks")
               (:file "scheduler"))
  :in-order-to ((test-op (test-op "blackboard-protocol/tests"))))

(defsystem "blackboard-protocol/tests"
  :depends-on ("blackboard-protocol" "capability-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "sections-test")
               (:file "update-sections-test")
               (:file "watchers-test")
               (:file "workspace-test")
               (:file "scheduler-test")
               (:file "chooser-test")
               (:file "ks-test")
               (:file "capability-package")
               (:file "capability-test")
               (:file "policy-test")
               (:file "refusal-test")
               (:file "threshold-policy-test")
               (:file "coding-agent-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
