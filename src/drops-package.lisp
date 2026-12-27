(defpackage #:ui-spec.drops
  (:use #:cl #:spec-protocol)
  (:documentation "The checked model of drops on one ui-protocol run: who may drop what where, judged by
the node that is dragged, also for a drop that waited (cl-stack docs/capabilities/ui.md, \"Drops:
the source, and a dropped text\").")
  (:export
   ;; the spec: a CLOS class and a Quint module
   #:ui-drops-model
   ;; constants
   #:views #:max-commit #:max-drops #:history
   ;; state (accessors)
   #:ud-ruled #:ud-commit #:ud-births #:ud-at #:ud-last-at #:ud-off #:ud-spot
   #:ud-link #:ud-view-commit #:ud-shows #:ud-given #:ud-outbox #:ud-drops
   #:ud-taken #:ud-last-results #:ud-judged #:ud-fault
   ;; who drops
   #:drop-on-bin #:agent-drop #:display-drop #:outside-drop #:leave #:come-back
   ;; actions of the program
   #:init #:any-init #:faulty-init #:remount #:toggle-card #:switch-card #:move-bin
   ;; invariants
   #:rules-need-a-source #:source-drags-the-payload #:locked-stays #:not-on-itself
   #:source-is-mounted #:source-was-sent #:target-is-shown #:access-when-it-lands
   #:kept-commits-only
   #:*invariants* #:*faults* #:*scenarios* #:*away*))
