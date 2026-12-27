(defpackage #:ui-spec.wire-model
  (:use #:cl #:spec-protocol)
  (:documentation "The checked model of the wire between a ui-protocol run and one view outside its
image: messages in flight, acknowledgements, FROM and SEEN, a gap answered by RESYNC, and the
return to a new run (cl-stack docs/capabilities/ui.md, \"UW contract\").")
  (:export
   ;; the spec: a CLOS class and a Quint module
   #:ui-wire-model
   ;; constants
   #:max-events #:max-commit #:max-run #:history
   ;; state (accessors)
   #:uw-run-id #:uw-commit #:uw-title #:uw-node #:uw-births #:uw-title-at #:uw-node-at #:uw-secrets
   #:uw-known #:uw-link #:uw-acked #:uw-acked-commit #:uw-memory
   #:uw-to-run #:uw-to-view
   #:uw-view-link #:uw-view-run #:uw-view-commit #:uw-view-title #:uw-view-node
   #:uw-synced #:uw-asked #:uw-moved #:uw-status #:uw-verdict #:uw-made #:uw-aimed
   #:uw-answers #:uw-leaked #:uw-times #:uw-first-here #:uw-early #:uw-lost #:uw-fault
   ;; actions of the view and the channel
   #:init #:faulty-init #:connect #:cut #:lose-frame #:pump-run #:pump-view
   #:fire #:resend #:forget
   ;; actions of the program and its host
   #:commit-title #:toggle-node #:commit-secret #:restart-run
   ;; invariants
   #:at-most-once #:no-early-seen #:quiet-is-settled #:no-secret-on-the-wire #:asks-once
   #:same-commit-same-tree
   #:*invariants* #:*faults* #:*scenarios* #:*away* #:in-order #:uw-handed #:as-built-init #:*as-built* #:counts-from-what-it-has #:uw-judged-to))
