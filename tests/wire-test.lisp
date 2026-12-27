(in-package #:ui-spec/tests)

;;; ui-wire between the run and its views (ui-spec#3). Two drivers:
;;; - WIRED:WIRE-DRIVER replays the traces of UI-RUN-MODEL with a channel in the
;;;   middle, through the view operations a HEADLESS-DRIVER has;
;;; - WIRED:MESSAGE-DRIVER replays the traces of UI-WIRE-MODEL message by message.
;;; The traces of the second are tests/fixtures/wire-*: step, away, scenario-<name>
;;; and asbuilt from AS-BUILT-INIT, unheard from INIT, fault-<name> from FAULTY-INIT.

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
  (loop for kind in '("step" "away" "scenario")
        do (loop for (name . trace) in (wire-traces kind)
                 do (ok (eq :ok (replay-messages trace)) name)))
  (ok (= (length model:*scenarios*) (length (wire-traces "scenario"))) "a trace per scenario"))

(deftest the-wire-does-not-follow-a-broken-model
  (loop for (name . trace) in (wire-traces "fault")
        do (ok (typep (replay-messages trace) 'spec-conformance-divergence) name)))

(deftest a-view-that-never-got-a-frame
  ;; A returning view that says no commit and acknowledged none: the contract gives it the
  ;; tree, ui-wire 0.9.0 ops from the last frame it sent. Either is accepted, nothing else.
  (flet ((unheard-p (c)
           (and (typep c 'spec-conformance-divergence)
                (equal "pumpRun" (divergence-action c)) (equal "toView" (divergence-variable c)))))
    (let* ((as-built (cdr (first (wire-traces "asbuilt"))))
           (contract (cdr (first (wire-traces "unheard"))))
           (built (replay-messages as-built))
           (kept (replay-messages contract)))
      (ok (equal '("COUNTS-FROM-WHAT-IT-HAS")
                 (mapcar #'string (replay-to-the-fault 'model:ui-wire-model as-built)))
          "what is built breaks the contract")
      (ok (null (replay-to-the-fault 'model:ui-wire-model contract)))
      (ok (or (and (eq :ok built) (unheard-p kept))
              (and (unheard-p built) (eq :ok kept)))
          (if (eq :ok built) "ui-wire counts from a frame that was lost" "ui-wire gives the tree")))))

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

(defun built-invariants ()
  "The invariants ui-wire keeps as it is built."
  (set-difference model:*invariants* (mapcar #'cdr model:*as-built*)))

(deftest the-wire-conforms-to-fresh-simulations
  (with-quint
    (loop for step in '(nil "awayStep")
          do (ok (eq :ok (result-status (spec-protocol:simulate 'model:ui-wire-model
                                                                :step step :invariants model:*invariants*
                                                                :max-steps 30 :max-samples 1000)))
                 "the contract keeps every invariant")
             (let ((r (spec-protocol:simulate 'model:ui-wire-model
                                              :init "asBuiltInit" :step step :invariants (built-invariants)
                                              :max-steps 30 :max-samples 1000 :n-traces 20)))
               (ok (eq :ok (result-status r)) (format nil "as built, seed ~a" (result-seed r)))
               (ok (every (lambda (trace) (eq :ok (replay-messages trace))) (result-traces r))
                   "ui-wire conforms")))))

(defun freeze-wire-fixtures ()
  "Rewrite the fixtures of UI-WIRE-MODEL."
  (write-golden 'model:ui-wire-model "ui-wire.qnt")
  (delete-fixtures "wire-")
  (flet ((sim (n seed step &rest keys)
           (result-traces (apply #'spec-protocol:simulate 'model:ui-wire-model :n-traces n :seed seed
                                 :step step :max-steps 30 keys))))
    (let ((built (list :init "asBuiltInit" :invariants (built-invariants) :max-samples 1000)))
      (freeze "wire-step" (apply #'sim 6 1 nil built))
      (freeze "wire-away" (apply #'sim 6 2 "awayStep" built)))
    (freeze "wire-asbuilt"
            (sim 1 3 nil :init "asBuiltInit" :max-samples 5000
                 :invariants (mapcar #'cdr model:*as-built*)))
    ;; the contract's trace that is told apart from it soonest
    (let ((told (loop for trace in (sim 200 4 nil :max-samples 200)
                      for c = (replay-messages trace)
                      when (typep c 'spec-conformance-divergence)
                        collect (cons (divergence-step-index c) trace))))
      (when told
        (freeze "wire-unheard" (list (cdr (first (sort told #'< :key #'car))))))))
  (freeze-hunted "wire" 'model:ui-wire-model model:*faults* model:*scenarios* model:*away*
                 :max-steps 24 :max-samples 40000 :scenario-init "asBuiltInit"))
