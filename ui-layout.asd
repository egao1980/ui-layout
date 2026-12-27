(defsystem "ui-layout"
  :version "0.7.1"
  :description "Layout constraints for ui-protocol, solved through optimize-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ui-protocol" "0.14.0")
               (:version "optimize-protocol" "0.13.0")
               (:version "optimize-protocol/acceptance" "0.13.0")
               (:version "logic-protocol" "0.10.0")
               ;; rules and acceptance run on STACK-LOGIC:*LOGIC-BACKEND*; loading
               ;; this sets it
               (:version "logic-backend-datalog" "0.8.1")
               (:version "optimize-backend-cassowary" "0.2.0")
               (:version "log-protocol" "0.4.1"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "grammar")
               (:file "rules")
               (:file "layout")
               (:file "report")
               (:file "solve")
               (:file "session")
               (:file "node")
               (:file "facts")
               (:file "agent")
               (:file "containers")
               (:file "box")
               (:file "tree")
               (:file "views"))
  :in-order-to ((test-op (test-op "ui-layout/tests"))))

(defsystem "ui-layout/headless"
  :version "0.2.0"
  :description "Layouts of a headless ui-protocol run, solved: rectangles and cores in tests"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-layout"
               ;; ui-protocol/headless states no version of its own: the floor is
               ;; ui-layout's floor on ui-protocol
               "ui-protocol/headless")
  :pathname "headless"
  :serial t
  :components ((:file "package")
               (:file "headless")))

(defsystem "ui-layout/gallery"
  :version "0.3.0"
  :description "Programs that use the constrained container, with scripts and checks"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-layout")
  :pathname "gallery"
  :serial t
  :components ((:file "package")
               (:file "gallery")))

(defsystem "ui-layout/tests"
  :version "0.2.0"
  :description "The UY contract: Rove tests of ui-layout"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-layout"
               "ui-layout/headless"
               "ui-layout/gallery"
               (:version "optimize-backend-qp" "0.1.0")
               (:version "optimize-backend-osqp" "0.1.0")
               (:version "logic-protocol" "0.10.0")
               (:version "policy-protocol" "0.9.0")
               (:version "ui-wire" "0.13.0")
               (:version "log-protocol" "0.4.1")
               (:version "json-protocol" "0.17.0")
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "grammar-test")
               (:file "node-test")
               (:file "solve-test")
               (:file "content-test")
               (:file "infeasible-test")
               (:file "session-test")
               (:file "squared-test")
               (:file "acceptance-test")
               (:file "headless-test")
               (:file "gallery-test")
               (:file "review-test")
               (:file "tree-support")
               (:file "natural-test")
               (:file "containers-test")
               (:file "tree-test")
               (:file "nesting-test")
               (:file "scroll-test")
               (:file "tree-update-test")
               (:file "tree-review-test")
               (:file "width-test")
               (:file "rules-support")
               (:file "rules-test")
               (:file "rules-settle-test")
               (:file "rules-session-test")
               (:file "rules-tree-test")
               (:file "rules-why-test")
               (:file "rules-agent-test")
               (:file "rules-review-test")
               (:file "run-key-test")
               (:file "viewport-test")
               (:file "views-test")
               (:file "wire-support")
               (:file "wire-test")
               (:file "layout-message-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
