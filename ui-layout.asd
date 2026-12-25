(defsystem "ui-layout"
  :version "0.0.0"
  :description "Layout constraints for ui-protocol, solved through optimize-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "ui-protocol" "0.8.0")
               (:version "optimize-protocol" "0.4.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")))
