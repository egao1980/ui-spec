(defsystem "ui-spec"
  :version "0.1.0"
  :description "A checked model of the ui-protocol run, its views and their outbox: a defspec (CLOS protocol + Quint model) with an MBT driver for the headless view"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "spec-protocol" "0.2.1"))
  :serial t
  :pathname "src"
  :components ((:file "package")))
