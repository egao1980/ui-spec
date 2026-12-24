(defpackage #:ui-spec.headless
  (:use #:cl)
  ;; Public interface only: every name below is one its package exports.
  (:local-nicknames (#:ui #:stack-ui)
                    (#:hl #:stack-ui-headless)
                    (#:sp #:spec-protocol)
                    (#:mbt #:spec-protocol.mbt)
                    (#:itf #:spec-protocol.itf)
                    (#:model #:ui-spec))
  (:documentation "The replay driver of UI-SPEC:UI-RUN-MODEL: a headless ui-protocol run and
its scripted views (cl-stack docs/capabilities/ui.md, \"UM contract\", \"The driver\").")
  (:export #:headless-driver #:make-headless-driver
           #:driver-run #:driver-view #:driver-stop))
