(defpackage #:ui-spec.headless
  (:use #:cl)
  ;; Public interface only: every name below is one its package exports.
  (:local-nicknames (#:ui #:stack-ui)
                    (#:hl #:stack-ui-headless)
                    (#:policy #:stack-policy)
                    (#:sp #:spec-protocol)
                    (#:mbt #:spec-protocol.mbt)
                    (#:itf #:spec-protocol.itf)
                    (#:model #:ui-spec)
                    (#:views #:ui-spec.views))
  (:documentation "The replay drivers of UI-SPEC:UI-RUN-MODEL (cl-stack docs/capabilities/ui.md,
\"UM contract\", \"The driver\") and of UI-SPEC.VIEWS:UI-VIEWS-MODEL: a headless
ui-protocol run and its scripted views.")
  (:export #:headless-driver #:make-headless-driver
           #:driver-run #:driver-view #:driver-stop
           ;; the view operations of a HEADLESS-DRIVER: a subclass gives its own
           #:driver-attach #:driver-drop #:driver-return #:driver-close #:driver-fire #:driver-resend
           #:driver-view-commit #:driver-view-tree #:driver-view-frames #:driver-view-outbox
           #:driver-view-results #:driver-settle
           #:views-driver #:make-views-driver))
