(defsystem "ui-spec"
  :version "0.3.0"
  :description "A checked model of the ui-protocol run, its views and their outbox: a defspec (CLOS protocol + Quint model) with an MBT driver for the headless view"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "spec-protocol" "0.2.1"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "model")
               (:file "views-package")
               (:file "views-model")
               (:file "wire-package")
               (:file "wire-model")
               (:file "drops-package")
               (:file "drops-model"))
  :in-order-to ((test-op (test-op "ui-spec/tests"))))

(defsystem "ui-spec/headless"
  :description "spec-protocol.mbt drivers replaying ui-spec traces against a headless ui-protocol run and its scripted views"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-spec" (:version "ui-protocol" "0.23.0") "ui-protocol/headless"
               (:version "logic-protocol" "0.8.1") "policy-protocol")
  :serial t
  :pathname "headless"
  :components ((:file "package")
               (:file "driver")
               (:file "views-driver")
               (:file "drops-driver")))

(defsystem "ui-spec/wire"
  :description "spec-protocol.mbt drivers replaying ui-spec traces over ui-wire: a wire view and an endpoint on a channel that can lose messages"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-spec" "ui-spec/headless" (:version "ui-wire" "0.11.0"))
  :serial t
  :pathname "wire"
  :components ((:file "package")
               (:file "hose")
               (:file "driver")
               (:file "drops-driver")
               (:file "message-driver")
               (:file "message-replay")))

(defsystem "ui-spec/tests"
  :depends-on ("ui-spec" "ui-spec/headless" "ui-spec/wire"
               (:version "ui-protocol" "0.23.0") "ui-protocol/headless" (:version "ui-wire" "0.11.0")
               (:version "spec-backend-quint" "0.3.0")
               "process-backend-uiop" "json-backend-jzon"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "model-test")
               (:file "quint-test")
               (:file "headless-test")
               (:file "views-test")
               (:file "wire-test")
               (:file "drops-test"))
  :perform (test-op (o c)
                    ;; RUN-SUITE, not RUN: ROVE:RUN calls LOAD-SYSTEM, a recursive OPERATE
                    ;; inside this perform. TEST-OP already loaded the system.
                    (unless (symbol-call :rove :run-suite :ui-spec/tests)
                      (error "tests failed for ~A" (component-name c)))))
