(in-package #:ui-spec/tests)

;;; The Quint side. The golden file needs no tool; every other test skips
;;; without the quint CLI (QUINT_BIN or PATH), and the bounded check without a JDK.

(deftest ui-run-golden
  (ok (string= (fixture-text "ui-run.qnt") (spec-protocol:emit 'ui-run-model))
      "emitted Quint matches tests/fixtures/ui-run.qnt (regenerate with FREEZE-FIXTURES, never by hand)"))

(deftest typecheck-spec
  (with-quint
    (let ((r (spec-protocol:typecheck 'ui-run-model)))
      (ok (eq :ok (result-status r)) (format nil "~{~a~^; ~}" (result-errors r))))))

(deftest quint-runs
  (with-quint
    (let ((r (spec-protocol:run-tests 'ui-run-model)))
      (ok (eq :ok (result-status r)))
      (ok (null (result-failed r)))
      (ok (equal '("cancelAtLastDetachTest" "cancelWhenNoneLeftTest" "goneAfterRemountTest"
                   "queuedEventAppliesTest" "reattachRefusedTest" "resendAppliesOnceTest"
                   "sendBringsBackTest" "staleAfterHandlerChangeTest" "treeAfterHistoryTest")
                 (sort (copy-list (result-passed r)) #'string<))))))

(deftest simulation-keeps-invariants
  (with-quint
    (loop for (name . step) in *steps*
          for seed from 21
          unless (eq name :as-built)
            do (let ((r (spec-protocol:simulate 'ui-run-model :step step :invariants *invariants*
                                                              :seed seed :n-traces 2 :max-steps 30
                                                              :max-samples 500)))
                 (ok (eq :ok (result-status r)) (format nil "~(~a~) step" name))
                 (dolist (tr (result-traces r))
                   (ok (eq :ok (nth-value 1 (replay-on-clos tr))) "trace replays on CLOS"))))))

(deftest as-built-variant-is-caught
  (with-quint
    (loop for (nil . invariant) in *as-built*
          do (let ((r (spec-protocol:simulate 'ui-run-model :step (cdr (assoc :as-built *steps*))
                                                            :invariants (list invariant)
                                                            :seed 7 :max-steps 30 :max-samples 3000)))
               (ok (eq :violation (result-status r))
                   (format nil "~a fails once a given-up id attaches again" invariant))
               (ok (= 1 (length (result-traces r))))
               (ok (member "reattachFresh" (trace-actions (first (result-traces r))) :test #'equal)
                   "the counterexample goes through REATTACH-FRESH")))))

(deftest scenarios-are-reachable
  (with-quint
    (loop for (name . expression) in *scenarios*
          do (let ((r (spec-protocol:simulate 'ui-run-model :invariants (list expression)
                                                            :seed 3 :max-steps 30 :max-samples 5000)))
               (ok (eq :violation (result-status r)) (format nil "~(~a~) is reached" name))))))

(deftest verify-bounded-with-apalache
  (if (uiop:os-windows-p)
      (skip "quint 0.32.0 cannot start apalache-mc.bat (spawn EINVAL)")
      (with-java
        (let ((r (spec-protocol:verify 'ui-run-model :invariants *invariants* :max-steps 3)))
          (ok (eq :ok (result-status r)) (result-stdout r))
          (ok (eq :apalache (result-tool r)))))))

;;; Fixture generation (run by hand with quint installed; the tests only read the files)

(defun freeze (prefix traces)
  (loop for tr in traces
        for i from 0
        do (spec-protocol.itf:write-itf tr (fixture (format nil "~a-~d.itf.json" prefix i)))))

(defun freeze-fixtures ()
  "Rewrite tests/fixtures: the golden ui-run.qnt and the ITF traces the replay tests read.
regression-* traces are pinned evidence of divergences; they are kept."
  (with-open-file (out (fixture "ui-run.qnt") :direction :output :if-exists :supersede
                                              :external-format :utf-8)
    (write-string (spec-protocol:emit 'ui-run-model) out))
  (dolist (old (directory (merge-pathnames "*.itf.json" (fixture ""))))
    (unless (uiop:string-prefix-p "regression-" (pathname-name old))
      (delete-file old)))
  (flet ((sim (step seed n &rest keys)
           (result-traces (apply #'spec-protocol:simulate 'ui-run-model
                                 (append keys (list :step step :seed seed :n-traces n :max-steps 30
                                                    :max-samples (max n 100)))))))
    (freeze "link-step" (sim nil 1 6 :invariants *invariants*))
    (freeze "link-reattach"
            (let ((with-reattach (remove-if-not (lambda (tr) (member "reattachView" (trace-actions tr)
                                                                     :test #'equal))
                                                (sim "reattachStep" 2 40 :invariants *invariants*))))
              (subseq with-reattach 0 (min 3 (length with-reattach)))))
    (loop for (name . expression) in *scenarios*
          do (freeze (format nil "scenario-~(~a~)" name)
                     (sim nil 3 1 :invariants (list expression) :max-samples 5000)))
    (loop for (prefix . invariant) in *as-built*
          do (freeze prefix (sim "asBuiltStep" 7 1 :invariants (list invariant) :max-samples 3000)))))
