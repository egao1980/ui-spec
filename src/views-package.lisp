(defpackage #:ui-spec.views
  (:use #:cl #:spec-protocol)
  (:documentation "The checked model of several views on one ui-protocol run: a mirror per view
class, a frame per view per commit, subtree views, reported values and who is
owed them, access per view and the end of the run (cl-stack
docs/capabilities/ui.md, \"UV contract\").")
  (:export
   ;; the spec: a CLOS class and a Quint module
   #:ui-views-model
   ;; constants
   #:views #:readers #:max-commit #:max-reports #:history
   ;; state (accessors)
   #:uv-commit #:uv-ended #:uv-value #:uv-panel-on #:uv-place #:uv-field-at
   #:uv-full-change #:uv-mini-change #:uv-mirrors
   #:uv-used #:uv-link #:uv-shape #:uv-view-commit #:uv-sees #:uv-shown #:uv-conflict
   #:uv-owed #:uv-outbox #:uv-reports #:uv-frames #:uv-last-results
   #:uv-asked #:uv-reported #:uv-made-commit #:uv-writers #:uv-strays #:uv-fault
   ;; actions of a view
   #:init #:faulty-init #:attach-view #:drop-view #:return-view #:close-view #:report #:race
   ;; actions of the program
   #:commit-title #:commit-mini #:toggle-panel #:move-field #:commit-value #:quit
   ;; invariants
   #:connected-is-current #:views-agree #:no-echo-to-reporter #:end-detaches-all
   #:only-own-nodes #:readers-change-nothing #:mirror-per-class-in-use #:a-frame-per-commit
   #:*invariants* #:*faults* #:*scenarios* #:*away*))
