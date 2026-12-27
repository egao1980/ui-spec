(defpackage #:ui-spec/tests
  (:use #:cl #:rove #:ui-spec)
  (:local-nicknames (#:views #:ui-spec.views) (#:model #:ui-spec.wire-model) (#:drops #:ui-spec.drops)
                    (#:wired #:ui-spec.wire))
  (:import-from #:spec-protocol
                #:find-spec #:spec-equal #:map-get #:seq-elements #:set-elements #:check-invariants
                #:*check-invariants*
                #:spec-action-disabled #:spec-invariant-violation #:spec-invariant-violation-invariant
                #:spec-conformance-divergence
                #:divergence-variable #:divergence-action #:divergence-expected #:divergence-actual
                #:divergence-step-index
                #:result-status #:result-traces #:result-passed #:result-failed #:result-errors
                #:result-tool #:result-stdout #:result-seed)
  (:import-from #:spec-backend-quint #:quint-available-p #:quint-version #:use-quint-backend)
  (:import-from #:ui-spec.headless
                #:headless-driver #:make-headless-driver #:driver-run #:driver-view #:driver-stop
                #:make-views-driver #:make-drops-driver))
(in-package #:ui-spec/tests)

;;; The contract of slice UM (cl-stack docs/capabilities/ui.md, "UM contract").
;;; model-test: the CLOS side of UI-RUN-MODEL and the frozen traces on it.
;;; quint-test: the Quint side; every test but the golden file skips without quint.
;;; headless-test: the frozen traces on a headless ui-protocol run (UI-SPEC.HEADLESS).

(defun fixture (name)
  (asdf:system-relative-pathname "ui-spec" (format nil "tests/fixtures/~a" name)))

(defun fixture-text (name)
  "Read a fixture as UTF-8. Drop CR so a Windows checkout (CRLF) still matches LF emit."
  (with-open-file (in (fixture name) :external-format :utf-8)
    (let* ((text (make-string (file-length in)))
           (n (read-sequence text in)))
      (remove #\Return (subseq text 0 n)))))

(defun fixture-traces (prefix)
  "Frozen ITF traces tests/fixtures/PREFIX-*.itf.json as (name . trace), sorted by name."
  (mapcar (lambda (p) (cons (pathname-name p) (spec-protocol.itf:read-itf p)))
          (sort (directory (merge-pathnames (format nil "~a-*.itf.json" prefix) (fixture "")))
                #'string< :key #'namestring)))

(defparameter *contract-prefixes* '("link-step" "link-reattach" "scenario")
  "Fixtures made by the contract's steps: every one replays on the CLOS projection.")

(defparameter *as-built*
  '(("asbuilt-at-most-once" . at-most-once)
    ("asbuilt-no-apply-after-detach" . no-apply-after-detach)
    ("asbuilt-detached-is-final" . detached-is-final))
  "Fixture prefix -> the invariant its trace violates. The traces come from asBuiltStep
(REATTACH-FRESH: ui-protocol 0.4.0 as built, ui-protocol#18).")

(defmacro with-quint (&body body)
  "Run BODY only when the quint CLI is installed (QUINT_BIN or PATH); otherwise SKIP."
  `(if (quint-available-p)
       (progn ,@body)
       (skip "quint not installed")))

(defun java-major ()
  "The major version of the JDK at JAVA_HOME, from its release file, or NIL."
  (let* ((home (uiop:getenvp "JAVA_HOME"))
         (release (and home (probe-file (merge-pathnames "release" (uiop:ensure-directory-pathname home))))))
    (when release
      (with-open-file (in release :external-format :utf-8)
        (loop with key = "JAVA_VERSION=\""
              for line = (read-line in nil) while line
              when (uiop:string-prefix-p key line)
                return (parse-integer line :start (length key) :junk-allowed t))))))

(defun apalache-gap ()
  "Why quint cannot run Apalache here, or NIL when it can. quint 0.35 brings an Apalache
that needs Java 21, and starts it on Windows too."
  (if (not (quint-available-p))
      "no quint"
      (let* ((new (uiop:version<= "0.35.0" (quint-version)))
             (needed (if new 21 17))
             (java (java-major)))
        (cond ((and (uiop:os-windows-p) (not new)) "quint before 0.35 cannot start it on Windows")
              ((null java) "JAVA_HOME names no JDK")
              ((< java needed) (format nil "JAVA_HOME is a JDK ~d, and ~d is needed" java needed))))))

(defmacro with-apalache (&body body)
  `(let ((gap (apalache-gap)))
     (if gap
         (skip (format nil "quint cannot run Apalache here: ~a" gap))
         (progn ,@body))))

(defun fresh ()
  "An initialised UI-RUN-MODEL with the instance constants (views 1 and 2, history 1)."
  (let ((s (apply #'make-instance 'ui-run-model
                  (loop for (sym . value) in (spec-protocol.mbt:instance-consts 'ui-run-model)
                        collect (intern (symbol-name sym) :keyword) collect value))))
    (init s)
    s))

(defun link (s v) (map-get (um-link s) v))
(defun view-commit (s v) (map-get (um-view-commit s) v))
(defun applied (s v) (seq-elements (map-get (um-applied s) v)))
(defun result (s v id) (map-get (map-get (um-results s) v) id))
(defun last-results (s) (seq-elements (um-last-results s)))

(defun disabled-p (thunk)
  "True when THUNK signals SPEC-ACTION-DISABLED."
  (handler-case (progn (funcall thunk) nil)
    (spec-action-disabled () t)))

(defun violated (thunk)
  "The invariants THUNK violates (it goes on past each), in order, without duplicates."
  (let ((names '()))
    (handler-bind ((spec-invariant-violation
                     (lambda (c)
                       (pushnew (spec-invariant-violation-invariant c) names)
                       (continue c))))
      (funcall thunk))
    (reverse names)))

(defun trace-actions (trace)
  "The actions of TRACE after init, as strings (mbt::actionTaken)."
  (mapcar #'spec-protocol.itf:state-action-taken (rest (spec-protocol.itf:trace-states trace))))

(defun replay-on-clos (trace)
  "Replay TRACE on the CLOS projection. Returns the final state and :ok / :aborted."
  (spec-protocol.mbt:replay-trace (spec-protocol.mbt:make-clos-driver 'ui-run-model) trace))

(setup
  (process-backend-uiop:use-uiop-process-backend)
  (json-backend-jzon:use-jzon-backend)
  (use-quint-backend))
