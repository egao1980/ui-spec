(defpackage #:ui-spec.wire
  (:use #:cl)
  ;; Public interface only: every name below is one its package exports.
  (:local-nicknames (#:ui #:stack-ui)
                    (#:hl #:stack-ui-headless)
                    (#:wire #:ui-wire)
                    (#:sp #:spec-protocol)
                    (#:mbt #:spec-protocol.mbt)
                    (#:itf #:spec-protocol.itf)
                    (#:driver #:ui-spec.headless)
                    (#:model #:ui-spec.wire-model))
  (:documentation "The replay drivers that put ui-wire between the run and the view:
WIRE-DRIVER for UI-SPEC:UI-RUN-MODEL, WIRE-DROPS-DRIVER for UI-SPEC.DROPS:UI-DROPS-MODEL, and
MESSAGE-DRIVER for UI-SPEC.WIRE-MODEL:UI-WIRE-MODEL, where every message is taken when the
trace says so.")
  (:export #:wire-driver #:make-wire-driver
           #:wire-drops-driver #:make-wire-drops-driver
           #:message-driver #:make-message-driver
           ;; the channel of the drivers
           #:hose #:make-hose #:hose-inbox #:not-on-the-wire))
