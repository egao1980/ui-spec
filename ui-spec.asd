(defsystem "ui-spec"
  :version "0.1.0"
  :description "A checked model of the ui-protocol run, its views and their outbox: a defspec (CLOS protocol + Quint model) with an MBT driver for the headless view"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "spec-protocol" "0.2.1"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "model"))
  :in-order-to ((test-op (test-op "ui-spec/tests"))))

(defsystem "ui-spec/headless"
  :description "spec-protocol.mbt driver replaying ui-spec traces against a headless ui-protocol run and its scripted views"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ("ui-spec" (:version "ui-protocol" "0.4.0") "ui-protocol/headless")
  :serial t
  :pathname "headless"
  :components ((:file "package")
               (:file "driver")))

(defsystem "ui-spec/tests"
  :depends-on ("ui-spec" "ui-spec/headless" (:version "ui-protocol" "0.4.0") "ui-protocol/headless"
               (:version "spec-backend-quint" "0.2.1")
               "process-backend-uiop" "json-backend-jzon"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "model-test")
               (:file "quint-test")
               (:file "headless-test"))
  :perform (test-op (o c)
                    ;; RUN-SUITE, not RUN: ROVE:RUN calls LOAD-SYSTEM, a recursive OPERATE
                    ;; inside this perform. TEST-OP already loaded the system.
                    (unless (symbol-call :rove :run-suite :ui-spec/tests)
                      (error "tests failed for ~A" (component-name c)))))
