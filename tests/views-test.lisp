(in-package #:ui-spec/tests)

;;; UI-VIEWS-MODEL (ui-spec#2): the CLOS projection, the Quint side, and
;;; ui-protocol against its traces. The frozen traces are in tests/fixtures:
;;; views-step-* and views-away-* (random runs), views-scenario-<name>-0 and
;;; views-fault-<name>-0 (a trace of the model with one rule broken).

(defun views-traces (kind)
  (fixture-traces (format nil "views-~a" kind)))

(defun replay-on-views (trace &rest driver-keys)
  "Replay TRACE on a new VIEWS-DRIVER. Returns :OK, or the divergence."
  (let ((driver (apply #'make-views-driver driver-keys)))
    (unwind-protect
         (handler-case (nth-value 1 (spec-protocol.mbt:replay-trace driver trace))
           (spec-conformance-divergence (c) c))
      (driver-stop driver))))

(defun replay-to-the-fault (spec trace)
  "Replay TRACE on the CLOS projection of SPEC. Returns the invariants broken on the way."
  (violated (lambda ()
              (spec-protocol.mbt:replay-trace (spec-protocol.mbt:make-clos-driver spec) trace))))

(deftest views-golden
  (ok (equal (fixture-text "ui-views.qnt") (spec-protocol:emit 'views:ui-views-model))))

(deftest views-faults-break-their-invariant
  (testing "the model with one rule broken breaks the invariant of that rule"
    (loop for (fault . invariant) in views:*faults*
          do (loop for (name . trace) in (views-traces (format nil "fault-~(~a~)" fault))
                   do (ok (member invariant (replay-to-the-fault 'views:ui-views-model trace)
                                  :test #'string-equal)
                          name)))
    (ok (= (length views:*faults*) (length (views-traces "fault"))))))

(deftest views-conform-to-frozen-traces
  (loop for kind in '("step" "away" "scenario")
        do (loop for (name . trace) in (views-traces kind)
                 do (ok (null (replay-to-the-fault 'views:ui-views-model trace))
                        (format nil "~a: the CLOS projection" name))
                    (ok (eq :ok (replay-on-views trace)) (format nil "~a: ui-protocol" name))))
  (ok (= (length views:*scenarios*) (length (views-traces "scenario"))) "a trace per scenario"))

(deftest views-faults-diverge
  (testing "ui-protocol does not follow a model with a broken rule"
    (loop for (name . trace) in (views-traces "fault")
          do (ok (typep (replay-on-views trace) 'spec-conformance-divergence) name))))

(deftest views-driver-detects-other-runs
  (testing "a run that is configured otherwise is caught by the traces"
    (flet ((caught-in (kind &rest keys)
             (loop for (nil . trace) in (views-traces kind)
                   for c = (apply #'replay-on-views trace keys)
                   when (typep c 'spec-conformance-divergence)
                     return (divergence-variable c))))
      (ok (equal "lastResults" (caught-in "scenario-denied" :view-access :act))
          "a reader may change the value")
      (ok (equal "frames" (caught-in "scenario-owed-while-away" :commit-history 0))
          "the run keeps no commit")
      (ok (equal "commit" (caught-in "scenario-mirror-echo"
                                     :audience-rules (stack-ui:ui-audience-rules)))
          "a value reported in a mirror is no commit for its other views"))))

(deftest views-quint
  (with-quint
    (ok (eq :ok (result-status (spec-protocol:typecheck 'views:ui-views-model))))
    (let ((r (spec-protocol:run-tests 'views:ui-views-model)))
      (ok (eq :ok (result-status r)) (result-stdout r))
      (ok (= 7 (length (result-passed r)))))))

(deftest views-fresh-simulations-conform
  (with-quint
    (loop for step in '(nil "awayStep")
          do (let ((r (spec-protocol:simulate 'views:ui-views-model
                                              :step step :invariants views:*invariants*
                                              :max-steps 24 :max-samples 1000 :n-traces 20)))
               (ok (eq :ok (result-status r)) (format nil "invariants hold, seed ~a" (result-seed r)))
               (ok (every (lambda (trace) (eq :ok (replay-on-views trace))) (result-traces r))
                   "ui-protocol conforms")))))

(defun freeze-hunted (prefix spec faults scenarios away
                      &key (max-steps 16) (max-samples 20000) (scenario-init "init"))
  "Freeze a trace PREFIX-scenario-<name> per entry of SCENARIOS, from SCENARIO-INIT, and
PREFIX-fault-<name> per entry of FAULTS; those in AWAY are looked for with the step AWAY-STEP."
  (flet ((hunt (kind name invariant init)
           (let ((r (apply #'spec-protocol:simulate spec
                           :init init :invariants (list invariant)
                           :seed 5 :max-steps max-steps :max-samples max-samples
                           (when (member name away) '(:step "awayStep")))))
             (unless (eq :violation (result-status r))
               (error "No trace reaches the ~a ~a." kind name))
             (freeze (format nil "~a-~a-~(~a~)" prefix kind name) (result-traces r)))))
    (loop for (name . expression) in scenarios do (hunt "scenario" name expression scenario-init))
    (loop for (name . invariant) in faults do (hunt "fault" name invariant "faultyInit"))))

(defun freeze-views-fixtures ()
  "Rewrite the fixtures of UI-VIEWS-MODEL."
  (write-golden 'views:ui-views-model "ui-views.qnt")
  (delete-fixtures "views-")
  (flet ((sim (n seed step)
           (result-traces (spec-protocol:simulate 'views:ui-views-model :n-traces n :seed seed :step step
                                                  :max-steps 24 :invariants views:*invariants*))))
    (freeze "views-step" (sim 6 1 nil))
    (freeze "views-away" (sim 4 2 "awayStep")))
  (freeze-hunted "views" 'views:ui-views-model views:*faults* views:*scenarios* views:*away*))
