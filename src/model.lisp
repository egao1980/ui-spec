(in-package #:ui-spec)

;;; The ui-protocol run, its views and their outbox as one DEFSPEC: a CLOS
;;; protocol and a Quint module. Source of truth: cl-stack
;;; docs/capabilities/ui.md, "UD contract" and "UD contract decisions"
;;; (ui-protocol 0.4.0), cited below as UD and D<n>. The model is of the
;;; contract, not of the code; "UM contract" in the same brief says what is
;;; modelled and what is left out.
;;;
;;; The tree is one node with one handler, and at most one request (an alert).
;;; A commit of the program is one of four kinds: it changes another prop
;;; (COMMIT-PLAIN), sets the prop that holds the handler (COMMIT-HANDLER),
;;; mounts the node again under a new handle (COMMIT-REMOUNT) or mounts the
;;; request (COMMIT-ASK). An applied event changes no tree, so it is no commit
;;; (D11). An event is (view, id) and the commit it was made against; since
;;; the view names the node by handle (D5), "made before the last remount" is
;;; :gone and "made before the last change of the handler" is :stale (D7).
;;;
;;; Every action is atomic: what the run answers is in LAST-RESULTS and
;;; LAST-FRAME of the same step. Time is the action EXPIRE-AWAY: the clock
;;; passes the away timeout, so every view that is away is given up (D23).

(defparameter *invariants*
  '(at-most-once every-event-has-one-result results-agree returned-view-is-current
    detached-is-final no-apply-after-detach no-request-outlives-views)
  "The invariants of UI-RUN-MODEL, in the order of the UM contract.")

(defparameter *steps*
  '((:contract . nil) (:reattach . "reattachStep") (:as-built . "asBuiltStep"))
  "The step actions: the contract without REATTACH-VIEW (the default step),
with it, and with REATTACH-FRESH (ui-protocol 0.4.0 as built, ui-protocol#18).")

(defparameter *scenarios*
  '((:stale . "not(sawStale)") (:gone . "not(sawGone)") (:tree-frame . "not(sawTreeFrame)")
    (:cancel . "not(sawCancel)") (:lagging . "not(sawLagging)")
    (:detached-refusal . "not(sawDetachedRefusal)") (:queued-applied . "not(sawQueuedApplied)"))
  "Scenario name -> the Quint expression whose violation is a trace that reaches it.")

(defspec ui-run-model
    (:module "UiRun"
     :accessor-prefix "um-"
     :doc "ui-protocol 0.4.0 (UD contract): link states, at-most-once delivery, resync, the away timeout and the cancel set."
     :instance ("UiRunTest"
                (views (set 1 2))
                (max-commit 4)
                (max-events 2)
                (history 1)))

  (const views (set int))
  (const max-commit int)
  (const max-events int)
  (const history int)

  (type link (or :connected :away :detached))
  (type status (or :no-result :queued :applied :refused-gone :refused-stale :refused-detached))
  (type frame (or :no-frame :ops-frame :tree-frame))
  (type delivery (rec (remembered (map int status)) (applied (list int)) (out (list status))))

  ;; the run
  (var commit int)
  (var remount-at int)
  (var handler-at int)
  (var pending bool)
  (var awaited bool)
  (var cancels int)
  ;; the views: ids ever attached, ids given up, and two ghost sets
  (var used (set int))
  (var given-up (set int))
  (var reattached (set int))
  (var lagging (set int))
  (var link (map int link))
  (var view-commit (map int int))
  ;; a view's events: id -> the commit it was made against (0: no such event)
  (var next-id (map int int))
  (var made-at (map int (map int int)))
  (var outbox (map int (list int)))
  ;; id -> the first result the view got; id -> the result the run remembers
  (var results (map int (map int status)))
  (var remembered (map int (map int status)))
  ;; the ids that went through dispatch, in order, per view
  (var applied (map int (list int)))
  (var late int)
  ;; what the last action was answered
  (var last-results (list status))
  (var last-frame frame)

  (val event-ids (to 1 max-events))

  (def judge ((made int))
    "UD events 4-5, D7, D8: :gone before :stale; an event older than the kept commits is :stale."
    (:returns status)
    (if (< made remount-at)
        :refused-gone
        (if (or (< made handler-at) (< made (- commit history)))
            :refused-stale
            :applied)))

  (def deliver-one ((acc delivery) (made (map int int)) (id int))
    "UD events 2, D9: an id the run remembers gets that result and is not applied again."
    (:returns delivery)
    (if (/= (get (field acc remembered) id) :no-result)
        (with acc out (append (field acc out) (get (field acc remembered) id)))
        (let ((s (judge (get made id))))
          (rec (remembered (put (field acc remembered) id s))
               (applied (if (= s :applied) (append (field acc applied) id) (field acc applied)))
               (out (append (field acc out) s))))))

  (def delivery-of ((v int)) (:returns delivery)
    (rec (remembered (get remembered v)) (applied (get applied v)) (out (list))))

  (def live ((k int)) "The run has not given the view up." (:returns bool)
    (/= (get link k) :detached))

  (def no-live-after ((gone (set int))) (:returns bool)
    (forall views (lambda (k) (or (in k gone) (not (live k))))))

  (def queued-ids ((v int)) (:returns (set int))
    (foldl (get outbox v) (set) (lambda (s id) (union s (set id)))))

  (val commits-seen
    "UD headless script: each connected view takes each commit as a frame."
    (map-of ((k views))
      (if (and (= (get link k) :connected) (not (in k reattached)))
          (+ commit 1)
          (get view-commit k))))

  (action init
    (setf commit 1 remount-at 1 handler-at 1 pending nil awaited nil cancels 0
          used (set) given-up (set) reattached (set) lagging (set)
          link (map-of ((k views)) :detached)
          view-commit (map-of ((k views)) 0)
          next-id (map-of ((k views)) 0)
          made-at (map-of ((k views)) (map-of ((i event-ids)) 0))
          outbox (map-of ((k views)) (list))
          results (map-of ((k views)) (map-of ((i event-ids)) :no-result))
          remembered (map-of ((k views)) (map-of ((i event-ids)) :no-result))
          applied (map-of ((k views)) (list))
          late 0
          last-results (list)
          last-frame :no-frame))

  ;; ---- the views ----

  (action attach-view ((v int))
    "UD views: a new :connected view; it takes the whole tree as its first frame. D2: an id is used once."
    (:guard (in v views) (not (in v used)))
    (setf used (union used (set v))
          link (put link v :connected)
          view-commit (put view-commit v commit)
          awaited (or awaited pending)
          last-results (list)
          last-frame :tree-frame))

  (action reattach-view ((v int))
    "D2: an id is never used again in a run. A given-up id that attaches again changes nothing."
    (:guard (in v given-up) (not (in v reattached)))
    (setf last-results (list)
          last-frame :no-frame))

  (action reattach-fresh ((v int))
    "Not the contract: ui-protocol 0.4.0 as built (ui-protocol#18, 1). The given-up id becomes a new view with nothing remembered."
    (:guard (in v given-up) (not (in v reattached)))
    (setf reattached (union reattached (set v))
          link (put link v :connected)
          remembered (put remembered v (map-of ((i event-ids)) :no-result))
          last-results (list)
          last-frame :no-frame))

  (action drop-view ((v int))
    "UD views: the link dropped."
    (:guard (in v used) (= (get link v) :connected) (not (in v reattached)))
    (setf link (put link v :away)
          lagging (exclude lagging (set v))
          last-results (list)
          last-frame :no-frame))

  (action return-view ((v int))
    "Offline and reconnect, 1-3: the view says which commit it has and takes the ops or the tree, then sends its outbox in order. A view given up meanwhile stays :detached and its outbox comes back refused."
    (:guard (in v used) (not (in v reattached)))
    (if (= (get link v) :detached)
        (setf outbox (put outbox v (list))
              results (put results v (foldl (get outbox v) (get results v)
                                            (lambda (m id) (put m id :refused-detached))))
              last-results (foldl (get outbox v) (list) (lambda (out id) (append out :refused-detached)))
              last-frame :no-frame)
        (let ((d (foldl (get outbox v) (delivery-of v)
                        (lambda (acc id) (deliver-one acc (get made-at v) id)))))
          (setf link (put link v :connected)
                view-commit (put view-commit v commit)
                lagging (exclude lagging (set v))
                outbox (put outbox v (list))
                remembered (put remembered v (field d remembered))
                applied (put applied v (field d applied))
                results (put results v (foldl (get outbox v) (get results v)
                                              (lambda (m id) (put m id (get (field d remembered) id)))))
                last-results (field d out)
                last-frame (if (>= (get view-commit v) (- commit history)) :ops-frame :tree-frame)))))

  (action fire-event ((v int))
    "UD headless script: connected, the event is delivered at once with the next id and the view's commit; away, it waits in the outbox (offline rule :queue)."
    (:guard (in v used) (live v) (not (in v reattached)) (< (get next-id v) max-events))
    (let ((id (+ (get next-id v) 1))
          (made (put (get made-at v) (+ (get next-id v) 1) (get view-commit v))))
      (all
       (setf next-id (put next-id v id)
             made-at (put made-at v made)
             last-frame :no-frame)
       (if (= (get link v) :connected)
           (let ((d (deliver-one (delivery-of v) made id)))
             (setf remembered (put remembered v (field d remembered))
                   applied (put applied v (field d applied))
                   results (put results v (put (get results v) id (get (field d remembered) id)))
                   last-results (field d out)))
           (setf outbox (put outbox v (append (get outbox v) id))
                 last-results (list :queued))))))

  (action resend-event ((v int) (id int))
    "UD events 2 and 6, D10: an event sent before is sent again, as it was sent. A view the run does not have gets :detached; an away view that sends is back, with the tree it had."
    (:guard (in v used) (in id event-ids) (/= (get (get results v) id) :no-result))
    (if (= (get link v) :detached)
        (setf last-results (list :refused-detached)
              last-frame :no-frame)
        (let ((d (deliver-one (delivery-of v) (get made-at v) id)))
          (setf link (put link v :connected)
                lagging (if (and (= (get link v) :away) (< (get view-commit v) commit))
                            (union lagging (set v))
                            lagging)
                remembered (put remembered v (field d remembered))
                applied (put applied v (field d applied))
                late (if (and (in v given-up) (> (length (field d applied)) (length (get applied v))))
                         (+ late 1)
                         late)
                last-results (field d out)
                last-frame :no-frame))))

  (action close-view ((v int))
    "UD giving a view up: closed on purpose. When no view is left, the pending request gets its cancel form, and the program takes the request down (one commit)."
    (:guard (in v used) (live v) (not (in v reattached)))
    (setf link (put link v :detached)
          given-up (union given-up (set v))
          lagging (exclude lagging (set v))
          last-results (list)
          last-frame :no-frame)
    (if (and pending (no-live-after (set v)))
        (setf pending nil awaited nil cancels (+ cancels 1) commit (+ commit 1))))

  (action expire-away ()
    "D23: the clock passes the away timeout; every view that is away is given up."
    (:guard (exists views (lambda (k) (= (get link k) :away))))
    (let ((gone (filter views (lambda (k) (= (get link k) :away)))))
      (all
       (setf link (map-of ((k views)) (if (in k gone) :detached (get link k)))
             given-up (union given-up gone)
             last-results (list)
             last-frame :no-frame)
       (if (and pending (no-live-after gone))
           (setf pending nil awaited nil cancels (+ cancels 1) commit (+ commit 1))))))

  ;; ---- the program ----

  (action commit-plain ()
    "A commit that leaves the node and its handler alone (D7: another prop)."
    (:guard (< commit max-commit))
    (setf commit (+ commit 1)
          view-commit commits-seen
          lagging (set)
          last-results (list)
          last-frame :no-frame))

  (action commit-handler ()
    "A commit that sets the prop holding the handler (D7)."
    (:guard (< commit max-commit))
    (setf commit (+ commit 1)
          handler-at (+ commit 1)
          view-commit commits-seen
          lagging (set)
          last-results (list)
          last-frame :no-frame))

  (action commit-remount ()
    "A commit that mounts the node again: the old handle is gone (D5)."
    (:guard (< commit max-commit))
    (setf commit (+ commit 1)
          remount-at (+ commit 1)
          view-commit commits-seen
          lagging (set)
          last-results (list)
          last-frame :no-frame))

  (action commit-ask ()
    "A commit that mounts a request (D21): pending on every view not given up."
    (:guard (< commit max-commit) (not pending))
    (setf commit (+ commit 1)
          pending t
          awaited (exists views (lambda (k) (live k)))
          view-commit commits-seen
          lagging (set)
          last-results (list)
          last-frame :no-frame))

  ;; ---- invariants ----

  (invariant at-most-once
    "UD events 2: no event id goes through dispatch twice, whatever the order of drops, returns and resends."
    (forall views (lambda (v)
                    (= (size (foldl (get applied v) (set) (lambda (s id) (union s (set id)))))
                       (length (get applied v))))))

  (invariant every-event-has-one-result
    "Offline and reconnect, 3: an event is in the outbox or has a result, never both and never neither."
    (forall views (lambda (v)
                    (forall event-ids
                            (lambda (id)
                              (and (iff (<= id (get next-id v))
                                        (or (in id (queued-ids v))
                                            (/= (get (get results v) id) :no-result)))
                                   (not (and (in id (queued-ids v))
                                             (/= (get (get results v) id) :no-result)))))))))

  (invariant results-agree
    "D9: a result the run remembers is the result the view got."
    (forall views (lambda (v)
                    (or (in v reattached)
                        (forall event-ids
                                (lambda (id)
                                  (or (= (get (get remembered v) id) :no-result)
                                      (= (get (get remembered v) id) (get (get results v) id)))))))))

  (invariant returned-view-is-current
    "Offline and reconnect, 1: a connected view is on the run's commit, unless a send brought it back (D10) and no commit followed."
    (forall views (lambda (v)
                    (or (/= (get link v) :connected)
                        (in v lagging)
                        (in v reattached)
                        (= (get view-commit v) commit)))))

  (invariant detached-is-final
    "UD views, D2: a view never moves out of :detached."
    (forall given-up (lambda (v) (= (get link v) :detached))))

  (invariant no-apply-after-detach
    "UD events 6: no event of a given-up view goes through dispatch."
    (= late 0))

  (invariant no-request-outlives-views
    "D21, D22: a request that a view was asked is not pending once no view is left."
    (or (not (and pending awaited))
        (exists views (lambda (k) (live k)))))

  ;; ---- scenarios (reached by simulating against their negation) ----

  (val saw-stale (exists views (lambda (v) (exists event-ids (lambda (id) (= (get (get results v) id) :refused-stale))))))
  (val saw-gone (exists views (lambda (v) (exists event-ids (lambda (id) (= (get (get results v) id) :refused-gone))))))
  (val saw-detached-refusal
    (exists views (lambda (v) (exists event-ids (lambda (id) (= (get (get results v) id) :refused-detached))))))
  (val saw-tree-frame (and (= last-frame :tree-frame) (> commit 1) (exists views (lambda (v) (> (get next-id v) 0)))))
  (val saw-cancel (> cancels 0))
  (val saw-lagging (> (size lagging) 0))
  (val saw-queued-applied
       "A return that got the ops and one applied event made against an older commit."
       (and (= last-frame :ops-frame)
            (= last-results (list :applied))
            (exists views (lambda (v)
                            (and (> (get next-id v) 0)
                                 (= (get (get results v) (get next-id v)) :applied)
                                 (< (get (get made-at v) (get next-id v)) commit)
                                 (= (get link v) :connected)
                                 (= (get view-commit v) commit)
                                 (not (in v lagging)))))))
  (:spec-only
   (action step
     (nondet (v (one-of views))
       (nondet (id (one-of event-ids))
         (any (attach-view v) (drop-view v) (return-view v) (fire-event v) (resend-event v id)
              (close-view v) expire-away
              commit-plain commit-handler commit-remount commit-ask))))
   (action reattach-step
     (nondet (v (one-of views))
       (nondet (id (one-of event-ids))
         (any (attach-view v) (drop-view v) (return-view v) (fire-event v) (resend-event v id)
              (close-view v) expire-away (reattach-view v)
              commit-plain commit-handler commit-remount commit-ask))))
   (action as-built-step
     (nondet (v (one-of views))
       (nondet (id (one-of event-ids))
         (any (attach-view v) (drop-view v) (return-view v) (fire-event v) (resend-event v id)
              (close-view v) expire-away (reattach-fresh v)
              commit-plain commit-handler commit-remount commit-ask))))

   (run resend-applies-once-test
     (expect (then (then (then init (attach-view 1)) (fire-event 1)) (resend-event 1 1))
             (and (= (get applied 1) (list 1)) (= last-results (list :applied)))))
   (run stale-after-handler-change-test
     (expect (then (then (then (then (then init (attach-view 1)) (drop-view 1)) (fire-event 1)) commit-handler)
                   (return-view 1))
             (and (= last-results (list :refused-stale)) (= last-frame :ops-frame)
                  (= (get applied 1) (list)) (= (get view-commit 1) commit))))
   (run gone-after-remount-test
     (expect (then (then (then (then (then init (attach-view 1)) (drop-view 1)) (fire-event 1)) commit-remount)
                   (return-view 1))
             (= last-results (list :refused-gone))))
   (run tree-after-history-test
     (expect (then (then (then (then (then (then init (attach-view 1)) (drop-view 1)) (fire-event 1)) commit-plain)
                         commit-plain)
                   (return-view 1))
             (and (= last-frame :tree-frame) (= last-results (list :refused-stale))
                  (= (get view-commit 1) 3))))
   (run queued-event-applies-test
     (expect (then (then (then (then (then init (attach-view 1)) (drop-view 1)) (fire-event 1)) commit-plain)
                   (return-view 1))
             (and (= last-frame :ops-frame) (= last-results (list :applied)) (= (get applied 1) (list 1)))))
   (run cancel-at-last-detach-test
     (expect (then (then (then (then init (attach-view 1)) (attach-view 2)) commit-ask) (close-view 1))
             (and pending (= cancels 0)))
     )
   (run cancel-when-none-left-test
     (expect (then (then (then (then (then (then init (attach-view 1)) (attach-view 2)) commit-ask) (close-view 1))
                         (drop-view 2))
                   expire-away)
             (and (not pending) (= cancels 1) (= commit 3) (= (get link 2) :detached))))
   (run reattach-refused-test
     (expect (then (then (then init (attach-view 1)) (close-view 1)) (reattach-view 1))
             (= (get link 1) :detached)))
   (run send-brings-back-test
     (expect (then (then (then (then (then init (attach-view 1)) (fire-event 1)) (drop-view 1)) commit-plain)
                   (resend-event 1 1))
             (and (= (get link 1) :connected) (= (get view-commit 1) 1) (in 1 lagging)
                  (= last-results (list :applied)) (= (get applied 1) (list 1)))))))
