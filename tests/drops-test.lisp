(in-package #:ui-spec/tests)

;;; UI-DROPS-MODEL (ui-spec#10): the CLOS projection, the Quint side, and ui-protocol
;;; and ui-wire against its traces. The frozen traces are in tests/fixtures:
;;; drops-step-* and drops-away-* (random runs), drops-scenario-<name>-0 and
;;; drops-fault-<name>-0 (a trace of the model with one rule broken).

(defun drops-traces (kind)
  (fixture-traces (format nil "drops-~a" kind)))

(defun replay-drops (trace driver)
  "Replay TRACE on DRIVER. Returns :OK, the divergence, or :NOT-ON-THE-WIRE."
  (unwind-protect
       (handler-case (nth-value 1 (spec-protocol.mbt:replay-trace driver trace))
         (spec-conformance-divergence (c) c)
         (wired:not-on-the-wire () :not-on-the-wire))
    (driver-stop driver)))

(deftest drops-golden
  (ok (equal (fixture-text "ui-drops.qnt") (spec-protocol:emit 'drops:ui-drops-model))))

(deftest drops-faults-break-their-invariant
  (loop for (fault . invariant) in drops:*faults*
        for traces = (drops-traces (format nil "fault-~(~a~)" fault))
        do (ok (= 1 (length traces)) (format nil "a trace of ~(~a~)" fault))
           (loop for (name . trace) in traces
                 do (ok (eq fault (spec-protocol.itf:state-value
                                   (first (spec-protocol.itf:trace-states trace)) "fault"))
                        (format nil "~a has its own fault" name))
                    (ok (member invariant (replay-to-the-fault 'drops:ui-drops-model trace)
                                :test #'string-equal)
                        name))))

(deftest drops-conform-to-frozen-traces
  (loop for kind in '("step" "away" "scenario")
        do (loop for (name . trace) in (drops-traces kind)
                 do (ok (null (replay-to-the-fault 'drops:ui-drops-model trace))
                        (format nil "~a: the CLOS projection" name))
                    (ok (eq :ok (replay-drops trace (make-drops-driver)))
                        (format nil "~a: ui-protocol" name))
                    ;; as far as a wire can say it
                    (ok (member (replay-drops trace (wired:make-wire-drops-driver))
                                '(:ok :not-on-the-wire))
                        (format nil "~a: ui-wire" name))))
  (ok (= (length drops:*scenarios*) (length (drops-traces "scenario"))) "a trace per scenario"))

(defparameter *drops-off-the-wire* '("drops-scenario-foreign-0.itf" "drops-fault-foreign-source-0.itf")
  "The scenarios and faults with a drop that names a node its view does not show.")

(deftest drops-on-the-wire
  (testing "which traces a wire can say to the end"
    (ok (equal *drops-off-the-wire*
               (loop for (name . trace) in (append (drops-traces "scenario") (drops-traces "fault"))
                     when (eq :not-on-the-wire (replay-drops trace (wired:make-wire-drops-driver)))
                       collect name)))))

(deftest drops-faults-diverge
  (testing "neither ui-protocol nor ui-wire follows a model with a broken rule"
    (loop for (name . trace) in (drops-traces "fault")
          do (ok (typep (replay-drops trace (make-drops-driver)) 'spec-conformance-divergence)
                 (format nil "~a: ui-protocol" name))
             (unless (member name *drops-off-the-wire* :test #'equal)
               (ok (typep (replay-drops trace (wired:make-wire-drops-driver))
                          'spec-conformance-divergence)
                   (format nil "~a: ui-wire" name))))))

(deftest drops-drivers-detect-other-runs
  (testing "a run that is configured otherwise answers a drop otherwise, and is caught"
    (loop for make in (list #'make-drops-driver #'wired:make-wire-drops-driver)
          do (flet ((caught-in (kind &rest keys)
                      (loop for (nil . trace) in (drops-traces kind)
                            for c = (replay-drops trace (apply make keys))
                            when (typep c 'spec-conformance-divergence)
                              return (divergence-variable c))))
               (dolist (kind '("scenario-without-source" "scenario-locked-while-away"))
                 (ok (equal "lastResults" (caught-in kind :drop-rules '()))
                     (format nil "~a: the program has no rule about drops" kind)))
               (ok (equal "lastResults" (caught-in "scenario-access-lost" :view-access :act))
                   "every view may drop anywhere")
               (ok (equal "lastResults" (caught-in "scenario-too-old" :commit-history 10))
                   "the run keeps every commit")))))

(deftest drops-quint
  (with-quint
    (ok (eq :ok (result-status (spec-protocol:typecheck 'drops:ui-drops-model))))
    (let ((r (spec-protocol:run-tests 'drops:ui-drops-model)))
      (ok (eq :ok (result-status r)) (result-stdout r))
      (ok (= 6 (length (result-passed r)))))))

(deftest drops-fresh-simulations-conform
  (with-quint
    (loop for step in '(nil "awayStep")
          do (let ((r (spec-protocol:simulate 'drops:ui-drops-model
                                              :init "anyInit" :step step :invariants drops:*invariants*
                                              :max-steps 20 :max-samples 1000 :n-traces 20)))
               (ok (eq :ok (result-status r)) (format nil "invariants hold, seed ~a" (result-seed r)))
               (ok (every (lambda (trace) (eq :ok (replay-drops trace (make-drops-driver))))
                          (result-traces r))
                   "ui-protocol conforms")
               (ok (notany (lambda (trace) (typep (replay-drops trace (wired:make-wire-drops-driver))
                                                  'spec-conformance-divergence))
                           (result-traces r))
                   "ui-wire conforms")))))

(defun freeze-drops-fixtures ()
  "Rewrite the fixtures of UI-DROPS-MODEL."
  (write-golden 'drops:ui-drops-model "ui-drops.qnt")
  (delete-fixtures "drops-")
  (flet ((sim (n seed step)
           (result-traces (spec-protocol:simulate 'drops:ui-drops-model
                                                  :init "anyInit" :n-traces n :seed seed :step step
                                                  :max-steps 20 :max-samples 1000
                                                  :invariants drops:*invariants*))))
    (freeze "drops-step" (sim 6 1 nil))
    (freeze "drops-away" (sim 6 2 "awayStep")))
  (freeze-hunted "drops" 'drops:ui-drops-model drops:*faults* drops:*scenarios* drops:*away*
                 :max-samples 40000 :scenario-init "anyInit"))
