(in-package #:ui-spec/tests)

;;; HEADLESS-DRIVER against ui-protocol: a headless run and its scripted views
;;; (stack-ui-headless), driven only through what ui-protocol exports. Frozen
;;; traces need no quint; fresh simulations do.
;;;
;;; A given-up id that attaches again (ui-protocol#18, 1) is the one place where
;;; ui-protocol 0.4.0 is known to leave the contract: the link-reattach traces
;;; diverge on it at reattachView/link, and the asbuilt traces conform. A
;;; ui-protocol that refuses the id turns both around. A-GIVEN-UP-ID-ATTACHED-AGAIN
;;; accepts either, and nothing else.

(defparameter *observed*
  '("commit" "pending" "cancels" "link" "viewCommit" "outbox" "results" "applied"
    "lastResults" "lastFrame")
  "The variables of UI-RUN-MODEL the driver observes on the run and its views.")

(defun replay-on-headless (trace &rest driver-keys)
  "Replay TRACE on a new HEADLESS-DRIVER made with DRIVER-KEYS, and stop its run.
Returns the status (:ok, :aborted or :diverged) and the divergence or NIL."
  (let ((driver (apply #'make-headless-driver driver-keys)))
    (unwind-protect
         (handler-case (values (nth-value 1 (spec-protocol.mbt:replay-trace driver trace)) nil)
           (spec-conformance-divergence (c) (values :diverged c)))
      (driver-stop driver))))

(defun divergence-text (c)
  (and c (format nil "step ~a ~a/~a: the model says ~s, ui-protocol ~s"
                 (divergence-step-index c) (divergence-action c) (divergence-variable c)
                 (divergence-expected c) (divergence-actual c))))

(defun diverged-at-p (status c action &optional variable)
  (and (eq :diverged status)
       (equal action (divergence-action c))
       (or (null variable) (equal variable (divergence-variable c)))))

(deftest driver-is-an-mbt-driver
  (ok (subtypep 'headless-driver 'spec-protocol.mbt:mbt-driver))
  (ok (typep (make-headless-driver) 'headless-driver))
  (ok (null (driver-run (make-headless-driver))) "no run before a replay")
  (ok (null (driver-stop (make-headless-driver))) "stopping without a run does nothing"))

(deftest driver-builds-a-headless-run
  (destructuring-bind ((name . trace) &rest more) (fixture-traces "link-step")
    (declare (ignore name more))
    (let* ((driver (make-headless-driver))
           (initial (first (spec-protocol.itf:trace-states trace)))
           (sut (spec-protocol.mbt:mbt-init driver initial)))
      (unwind-protect
           (let ((run (driver-run driver))
                 (observed (spec-protocol.mbt:mbt-observe driver sut)))
             (ok (= 1 (stack-ui:ui-run-commit run)) "a mounted headless run: commit 1")
             (ok (null (stack-ui:ui-views run)) "no view yet")
             (ok (typep (stack-ui:ui-run-away-timeout run) '(real (0)))
                 "the run gives away views up: EXPIRE-AWAY is the clock passing that")
             (ok (null (driver-view driver 1)))
             (dolist (variable *observed*)
               (let ((cell (assoc variable observed :test #'string=)))
                 (ok cell (format nil "~a is observed" variable))
                 (ok (and cell
                          (spec-protocol.mbt:mbt-compare
                           driver variable (spec-protocol.itf:state-value initial variable) (cdr cell)))
                     (format nil "~a agrees with the initial state" variable)))))
        (driver-stop driver))
      (ok (null (driver-run driver)) "DRIVER-STOP stops the run and forgets it"))))

(deftest driver-keeps-the-scripted-views
  (loop for (name . trace) in (fixture-traces "scenario-queued-applied")
        do (let ((driver (make-headless-driver)))
             (unwind-protect
                  (progn
                    (ok (eq :ok (nth-value 1 (spec-protocol.mbt:replay-trace driver trace))) name)
                    (let ((used (set-elements
                                 (spec-protocol.itf:state-value
                                  (car (last (spec-protocol.itf:trace-states trace))) "used"))))
                      (ok used "the trace attaches a view")
                      (dolist (v '(1 2))
                        (let ((view (driver-view driver v)))
                          (if (member v used)
                              (progn
                                (ok (typep view 'stack-ui-headless:headless-view)
                                    (format nil "view ~a is a scripted view" v))
                                (ok (eql v (stack-ui-headless:headless-view-id view))))
                              (ok (null view) (format nil "view ~a never attached" v)))))))
               (driver-stop driver)))))

(deftest headless-conforms-to-frozen-traces
  (dolist (prefix '("link-step" "scenario"))
    (let ((traces (fixture-traces prefix)))
      (ok traces (format nil "~a fixtures present" prefix))
      (loop for (name . trace) in traces
            do (multiple-value-bind (status c) (replay-on-headless trace)
                 (ok (eq :ok status) (or (divergence-text c) name)))))))

(deftest a-given-up-id-attached-again
  (let ((refused t)
        (reused t))
    (loop for (name . trace) in (fixture-traces "link-reattach")
          do (multiple-value-bind (status c) (replay-on-headless trace)
               (unless (eq :ok status) (setf refused nil))
               (ok (or (eq :ok status) (diverged-at-p status c "reattachView" "link"))
                   (or (divergence-text c) name))))
    (loop for (name . trace) in (fixture-traces "asbuilt")
          do (multiple-value-bind (status c) (replay-on-headless trace)
               (unless (eq :ok status) (setf reused nil))
               (ok (or (eq :ok status) (diverged-at-p status c "reattachFresh"))
                   (or (divergence-text c) name))))
    (ok (not (eq refused reused))
        (if reused
            "ui-protocol attaches a given-up id again: the as-built traces conform (ui-protocol#18)"
            "ui-protocol refuses a given-up id: the contract traces conform"))))

(deftest driver-detects-a-run-that-keeps-no-commits
  ;; The same headless run with :commit-history 0 is not the instance (history 1):
  ;; a view one commit behind gets the tree, and its queued event is :stale.
  (loop for (name . trace) in (fixture-traces "scenario-queued-applied")
        do (multiple-value-bind (status c) (replay-on-headless trace :commit-history 0)
             (ok (eq :diverged status) name)
             (when c
               (ok (member (divergence-variable c) '("lastResults" "lastFrame" "results" "applied")
                           :test #'equal)
                   (divergence-text c))))))

(deftest headless-conforms-to-fresh-simulations
  (with-quint
    (let ((r (spec-protocol:simulate 'ui-run-model :invariants *invariants* :seed 31
                                                   :n-traces 10 :max-steps 30 :max-samples 100)))
      (ok (eq :ok (result-status r)))
      (ok (= 10 (length (result-traces r))))
      (dolist (tr (result-traces r))
        (multiple-value-bind (status c) (replay-on-headless tr)
          (ok (eq :ok status) (or (divergence-text c) "conforms")))))))
