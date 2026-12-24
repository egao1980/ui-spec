(defpackage #:ui-spec
  (:use #:cl #:spec-protocol)
  (:documentation "The checked model of the ui-protocol run, its views and their outbox
(cl-stack docs/capabilities/ui.md, \"UM contract\").")
  (:export
   ;; the spec: a CLOS class and a Quint module
   #:ui-run-model
   ;; constants
   #:views #:max-commit #:max-events #:history
   ;; state (accessors)
   #:um-commit #:um-remount-at #:um-handler-at #:um-pending #:um-awaited #:um-cancels
   #:um-used #:um-given-up #:um-reattached #:um-lagging
   #:um-link #:um-view-commit #:um-next-id #:um-made-at #:um-outbox
   #:um-results #:um-remembered #:um-applied #:um-late
   #:um-last-results #:um-last-frame
   ;; actions of a view
   #:init #:attach-view #:drop-view #:return-view #:fire-event #:resend-event
   #:close-view #:expire-away
   ;; a given-up id attached again: the contract, and ui-protocol 0.4.0 as built
   #:reattach-view #:reattach-fresh
   ;; actions of the program (commits)
   #:commit-plain #:commit-handler #:commit-remount #:commit-ask
   ;; invariants
   #:at-most-once #:every-event-has-one-result #:results-agree
   #:returned-view-is-current #:detached-is-final #:no-apply-after-detach
   #:no-request-outlives-views
   #:*invariants* #:*steps* #:*scenarios*))
