(in-package #:ui-spec/tests)

;;; The CLOS side of UI-RUN-MODEL: the UD contract as scenarios, then the
;;; frozen Quint traces through spec-protocol.mbt's CLOS-DRIVER (no quint).

(deftest a-run-without-views
  (let ((s (fresh)))
    (ok (= 1 (um-commit s)) "the first mount is commit 1")
    (ok (eq :detached (link s 1)) "an id the run never had reads :detached")
    (ok (disabled-p (lambda () (drop-view s 1))))
    (ok (disabled-p (lambda () (fire-event s 1))))
    (ok (disabled-p (lambda () (return-view s 1))))
    (ok (disabled-p (lambda () (expire-away s))) "nobody is away")
    (ok (disabled-p (lambda () (attach-view s 3))) "3 is not a view of the instance")))

(deftest link-transitions
  (let ((s (fresh)))
    (attach-view s 1)
    (ok (eq :connected (link s 1)))
    (ok (eq :tree-frame (um-last-frame s)) "the first frame is the whole tree")
    (ok (= 1 (view-commit s 1)))
    (ok (disabled-p (lambda () (attach-view s 1))) "an id is used once")
    (drop-view s 1)
    (ok (eq :away (link s 1)))
    (ok (disabled-p (lambda () (drop-view s 1))) "away already")
    (return-view s 1)
    (ok (eq :connected (link s 1)))
    (ok (eq :ops-frame (um-last-frame s)) "nothing was missed: the ops, none of them")
    (close-view s 1)
    (ok (eq :detached (link s 1)))
    (ok (disabled-p (lambda () (close-view s 1))))
    (ok (disabled-p (lambda () (fire-event s 1))) "a closed view fires nothing")))

(deftest connected-views-follow-commits
  (let ((s (fresh)))
    (attach-view s 1)
    (attach-view s 2)
    (drop-view s 2)
    (commit-plain s)
    (ok (= 2 (um-commit s)))
    (ok (= 2 (view-commit s 1)) "a connected view takes each commit")
    (ok (= 1 (view-commit s 2)) "an away view is sent nothing")
    (commit-plain s)
    (commit-plain s)
    (ok (= 4 (um-commit s)))
    (ok (disabled-p (lambda () (commit-plain s))) "the instance stops at max-commit")))

(deftest at-most-once-on-resend
  (let ((s (fresh)))
    (attach-view s 1)
    (fire-event s 1)
    (ok (equal '(:applied) (last-results s)))
    (ok (equal '(1) (applied s 1)))
    (resend-event s 1 1)
    (ok (equal '(:applied) (last-results s)) "the result it got the first time")
    (ok (equal '(1) (applied s 1)) "not applied again")
    (ok (disabled-p (lambda () (resend-event s 1 2))) "no event 2 was sent")
    (fire-event s 1)
    (ok (equal '(1 2) (applied s 1)))
    (ok (disabled-p (lambda () (fire-event s 1))) "the instance stops at max-events")))

(deftest outbox-on-return
  (let ((s (fresh)))
    (attach-view s 1)
    (drop-view s 1)
    (fire-event s 1)
    (ok (equal '(:queued) (last-results s)))
    (ok (equal '(1) (seq-elements (map-get (um-outbox s) 1))))
    (ok (eq :no-result (result s 1 1)))
    (commit-plain s)
    (return-view s 1)
    (ok (equal '(:applied) (last-results s)) "node and handler unchanged: delivered")
    (ok (eq :ops-frame (um-last-frame s)))
    (ok (= 2 (view-commit s 1)) "the view ends on the current commit")
    (ok (null (seq-elements (map-get (um-outbox s) 1))))
    (ok (eq :applied (result s 1 1)))))

(deftest stale-gone-and-the-kept-commits
  (testing "a commit set the handler since: :stale"
    (let ((s (fresh)))
      (attach-view s 1) (drop-view s 1) (fire-event s 1) (commit-handler s) (return-view s 1)
      (ok (equal '(:refused-stale) (last-results s)))
      (ok (null (applied s 1)))))
  (testing "the node was mounted again: :gone, which goes before :stale"
    (let ((s (fresh)))
      (attach-view s 1) (drop-view s 1) (fire-event s 1) (commit-handler s) (commit-remount s)
      (return-view s 1)
      (ok (equal '(:refused-gone) (last-results s)))))
  (testing "older than the kept commits (history 1): the whole tree, and :stale"
    (let ((s (fresh)))
      (attach-view s 1) (drop-view s 1) (fire-event s 1) (commit-plain s) (commit-plain s)
      (return-view s 1)
      (ok (eq :tree-frame (um-last-frame s)))
      (ok (equal '(:refused-stale) (last-results s)))
      (ok (= 3 (view-commit s 1))))))

(deftest a-send-brings-an-away-view-back
  (let ((s (fresh)))
    (attach-view s 1)
    (fire-event s 1)
    (drop-view s 1)
    (commit-plain s)
    (resend-event s 1 1)
    (ok (eq :connected (link s 1)) "D10")
    (ok (= 1 (view-commit s 1)) "with the tree it had")
    (ok (equal '(1) (set-elements (um-lagging s))))
    (commit-plain s)
    (ok (= 3 (view-commit s 1)) "the next commit brings it up to date")
    (ok (null (set-elements (um-lagging s))))))

(deftest giving-up-and-the-cancel-set
  (let ((s (fresh)))
    (attach-view s 1)
    (attach-view s 2)
    (commit-ask s)
    (ok (um-pending s))
    (close-view s 1)
    (ok (um-pending s) "a view is left: the request waits")
    (ok (= 0 (um-cancels s)))
    (drop-view s 2)
    (fire-event s 2)
    (expire-away s)
    (ok (eq :detached (link s 2)) "the away period passed")
    (ok (not (um-pending s)) "no view is left: the request got its cancel form")
    (ok (= 1 (um-cancels s)))
    (ok (= 3 (um-commit s)) "the program took the request down")
    (return-view s 2)
    (ok (equal '(:refused-detached) (last-results s)) "the outbox of a view given up comes back refused")
    (ok (eq :detached (link s 2)))
    (resend-event s 2 1)
    (ok (equal '(:refused-detached) (last-results s)))
    (ok (null (applied s 2)))))

(deftest a-given-up-id-is-not-attached-again
  (let ((s (fresh)))
    (attach-view s 1)
    (fire-event s 1)
    (close-view s 1)
    (ok (disabled-p (lambda () (attach-view s 1))))
    (reattach-view s 1)
    (ok (eq :detached (link s 1)) "D2: the contract refuses")
    (resend-event s 1 1)
    (ok (equal '(:refused-detached) (last-results s)))
    (ok (equal '(1) (applied s 1)))))

(deftest invariants-catch-the-as-built-variant
  (let* ((s (fresh))
         (names (violated (lambda ()
                            (attach-view s 1)
                            (fire-event s 1)
                            (close-view s 1)
                            (reattach-fresh s 1)
                            (resend-event s 1 1)))))
    (ok (equal '(1 1) (applied s 1)) "event 1 went through dispatch twice")
    (ok (member 'detached-is-final names))
    (ok (member 'at-most-once names))
    (ok (member 'no-apply-after-detach names))
    (ok (null (set-difference names *invariants*)))))

(deftest the-invariants-are-the-contract-list
  (ok (equal '(at-most-once every-event-has-one-result results-agree returned-view-is-current
               detached-is-final no-apply-after-detach no-request-outlives-views)
             *invariants*))
  (ok (equal (mapcar #'spec-protocol:decl-lisp-name
                     (spec-protocol:module-invariants (find-spec 'ui-run-model)))
             *invariants*)
      "every invariant of the spec is listed, in order"))

;;; ---- frozen traces ----

(deftest fixtures-present
  (ok (= 6 (length (fixture-traces "link-step"))))
  (ok (= 3 (length (fixture-traces "link-reattach"))))
  (ok (= (length *scenarios*) (length (fixture-traces "scenario"))))
  (ok (= 3 (length (fixture-traces "asbuilt"))))
  (dolist (entry (fixture-traces "link-reattach"))
    (ok (member "reattachView" (trace-actions (cdr entry)) :test #'equal) (car entry))))

(deftest contract-traces-replay-on-clos
  (dolist (prefix *contract-prefixes*)
    (loop for (name . trace) in (fixture-traces prefix)
          do (ok (eq :ok (nth-value 1 (replay-on-clos trace))) name))))

(defun scenario-reached-p (name s)
  "True when the final state S of the scenario fixture NAME shows what it names."
  (flet ((some-result (status)
           (loop for v in '(1 2) thereis (loop for id in '(1 2) thereis (eq status (result s v id))))))
    (ecase name
      (:stale (some-result :refused-stale))
      (:gone (some-result :refused-gone))
      (:detached-refusal (some-result :refused-detached))
      (:tree-frame (and (eq :tree-frame (um-last-frame s)) (> (um-commit s) 1)))
      (:cancel (plusp (um-cancels s)))
      (:lagging (set-elements (um-lagging s)))
      (:queued-applied (and (eq :ops-frame (um-last-frame s)) (equal '(:applied) (last-results s)))))))

(deftest scenario-traces-reach-what-they-name
  (loop for (name . nil) in *scenarios*
        for traces = (fixture-traces (format nil "scenario-~(~a~)" name))
        do (ok (= 1 (length traces)) (format nil "one ~(~a~) fixture" name))
           (loop for (file . trace) in traces
                 do (ok (scenario-reached-p name (replay-on-clos trace)) file))))

(deftest as-built-traces-violate-their-invariant
  (loop for (prefix . invariant) in *as-built*
        for traces = (fixture-traces prefix)
        do (ok (= 1 (length traces)) prefix)
           (loop for (file . trace) in traces
                 do (ok (member "reattachFresh" (trace-actions trace) :test #'equal) file)
                    (let ((s (let ((*check-invariants* nil)) (replay-on-clos trace))))
                      (ok (member invariant (violated (lambda () (check-invariants s))))
                          (format nil "~a ends in a state that violates ~a" file invariant))))))
