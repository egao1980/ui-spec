(in-package #:ui-spec/tests)

;;; ui-wire between the run and its views (ui-spec#3). Two drivers:
;;; - WIRED:WIRE-DRIVER replays the traces of UI-RUN-MODEL with a channel in the
;;;   middle, through the view operations a HEADLESS-DRIVER has;
;;; - WIRED:MESSAGE-DRIVER replays the traces of UI-WIRE-MODEL message by message.
;;; The traces of the second are tests/fixtures/wire-*: step, away and scenario-<name>
;;; from INIT, fault-<name> from FAULTY-INIT, and unheard, which is kept: a view that
;;; lost its first frame and comes back with nothing (ui-wire#29).

(defun replay-with (driver trace)
  "Replay TRACE on DRIVER. Returns :OK, or the condition that ended it."
  (unwind-protect
       (handler-case (nth-value 1 (spec-protocol.mbt:replay-trace driver trace))
         (spec-conformance-divergence (c) c)
         (wired:not-on-the-wire (c) c))
    (driver-stop driver)))

;;; ---- UI-RUN-MODEL over the wire ----

(deftest a-link-over-the-wire-conforms
  (testing "the traces of the headless view, with ui-wire in the middle"
    (let ((whole '()))
      (loop for kind in '("link-step" "link-reattach" "scenario")
            do (loop for (name . trace) in (fixture-traces kind)
                     for answer = (replay-with (wired:make-wire-driver) trace)
                     do (when (eq :ok answer) (push name whole))
                        ;; a view without a link cannot send an event again: conforms until there
                        (ok (or (eq :ok answer) (typep answer 'wired:not-on-the-wire)) name)))
      (ok (<= 10 (length whole)) "most of them to their end"))))

(deftest a-given-up-id-stays-given-up-over-the-wire
  (loop for (name . trace) in (fixture-traces "asbuilt")
        for c = (replay-with (wired:make-wire-driver) trace)
        do (ok (and (typep c 'spec-conformance-divergence)
                    (equal "reattachFresh" (divergence-action c)))
               name)))

(deftest the-wire-driver-detects-a-run-that-keeps-no-commits
  (loop for (name . trace) in (fixture-traces "scenario-queued-applied")
        do (ok (typep (replay-with (wired:make-wire-driver :commit-history 0) trace)
                      'spec-conformance-divergence)
               name)))

;;; ---- UI-WIRE-MODEL ----

(defun wire-traces (kind)
  (fixture-traces (format nil "wire-~a" kind)))

(defun replay-messages (trace &rest driver-keys)
  (replay-with (apply #'wired:make-message-driver driver-keys) trace))

(deftest wire-golden
  (ok (equal (fixture-text "ui-wire.qnt") (spec-protocol:emit 'model:ui-wire-model))))

(deftest wire-faults-break-their-invariant
  (testing "the model with one rule broken breaks the invariant of that rule"
    (loop for (fault . invariant) in model:*faults*
          do (loop for (name . trace) in (wire-traces (format nil "fault-~(~a~)" fault))
                   do (ok (member invariant (replay-to-the-fault 'model:ui-wire-model trace)
                                  :test #'string-equal)
                          name)))
    (ok (= (length model:*faults*) (length (wire-traces "fault"))))))

(deftest the-wire-conforms-to-frozen-traces
  (loop for kind in '("step" "away" "scenario" "unheard")
        do (loop for (name . trace) in (wire-traces kind)
                 do (ok (null (replay-to-the-fault 'model:ui-wire-model trace))
                        (format nil "~a: the CLOS projection" name))
                    (ok (eq :ok (replay-messages trace)) (format nil "~a: ui-wire" name))))
  (ok (= 1 (length (wire-traces "unheard"))))
  (ok (= (length model:*scenarios*) (length (wire-traces "scenario"))) "a trace per scenario"))

(deftest the-wire-does-not-follow-a-broken-model
  (loop for (name . trace) in (wire-traces "fault")
        do (ok (typep (replay-messages trace) 'spec-conformance-divergence) name)))

(deftest a-view-that-never-got-a-frame
  (testing "the run does not count from a frame the view may never have got"
    (let ((c (replay-messages (cdr (first (wire-traces "fault-counts-from-handed"))))))
      (ok (typep c 'spec-conformance-divergence))
      (ok (equal "pumpRun" (divergence-action c)))
      (ok (equal "toView" (divergence-variable c)) "the tree, and not ops"))))

(deftest the-message-driver-detects-other-ends
  (flet ((caught-in (kind &rest keys)
           (loop for (nil . trace) in (wire-traces kind)
                 for c = (apply #'replay-messages trace keys)
                 when (typep c 'spec-conformance-divergence)
                   return (divergence-variable c))))
    (ok (equal "toView" (caught-in "scenario-resynced" :commit-history 0)) "the run keeps no commit")
    (ok (equal "leaked" (caught-in "step" :secret nil)) "a field that is not marked secret")))

(deftest wire-quint
  (with-quint
    (ok (eq :ok (result-status (spec-protocol:typecheck 'model:ui-wire-model))))
    (let ((r (spec-protocol:run-tests 'model:ui-wire-model)))
      (ok (eq :ok (result-status r)) (result-stdout r))
      (ok (= 3 (length (result-passed r)))))))

(deftest the-wire-conforms-to-fresh-simulations
  (with-quint
    (loop for step in '(nil "awayStep")
          do (let ((r (spec-protocol:simulate 'model:ui-wire-model
                                              :step step :invariants model:*invariants*
                                              :max-steps 30 :max-samples 1000 :n-traces 20)))
               (ok (eq :ok (result-status r)) (format nil "invariants hold, seed ~a" (result-seed r)))
               (ok (every (lambda (trace) (eq :ok (replay-messages trace))) (result-traces r))
                   "ui-wire conforms")))))

(defun freeze-wire-fixtures ()
  "Rewrite the fixtures of UI-WIRE-MODEL, but for wire-unheard, which is kept."
  (write-golden 'model:ui-wire-model "ui-wire.qnt")
  (delete-fixtures "wire-step" "wire-away" "wire-scenario" "wire-fault")
  (flet ((sim (n seed step)
           (result-traces (spec-protocol:simulate 'model:ui-wire-model :n-traces n :seed seed
                                                                       :step step :max-steps 30 :max-samples 1000
                                                                       :invariants model:*invariants*))))
    (freeze "wire-step" (sim 6 1 nil))
    (freeze "wire-away" (sim 6 2 "awayStep")))
  (freeze-hunted "wire" 'model:ui-wire-model model:*faults* model:*scenarios* model:*away*
                 :max-steps 24 :max-samples 40000))
