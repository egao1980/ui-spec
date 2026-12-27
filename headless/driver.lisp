(in-package #:ui-spec.headless)

;;; Replays UI-RUN-MODEL traces against ui-protocol: a headless run of the
;;; driver's own program, and scripted views as the driver's hands.
;;;
;;; Brief: cl-stack docs/capabilities/ui.md, "UM contract" ("The driver") and
;;; "UM contract decisions". The driver uses only what ui-protocol,
;;; ui-protocol/headless and spec-protocol export.
;;;
;;; Where each observation comes from (UM decision 10): the link from the run,
;;; what was applied from the program's log, the commits, outboxes and results
;;; from the scripted views, and the last answer from what the script returned.
;;; Nothing is taken from the trace: MBT-APPLY reads the trace state for its
;;; index only. A trace that diverges is a finding about ui-protocol or about
;;; the model; the driver has no case for a trace, a step or an expected value.

;;; ---- The instance ----

(defun instance-const (name)
  "The value of the constant NAME in the instance of UI-RUN-MODEL the traces come from."
  (cdr (assoc name (mbt:instance-consts 'model:ui-run-model))))

(defun view-ids ()
  "The view ids of the instance: the domain of every map per view."
  (sp:set-elements (instance-const 'model:views)))

(defun event-ids ()
  "The event ids of the instance, 1..MAX-EVENTS: the domain of a view's results."
  (loop for id from 1 to (instance-const 'model:max-events) collect id))

;;; ---- The program ----
;;;
;;; One node with a handler (a button) under a container (a window), and an
;;; alert with :ON-CLOSE while the request is pending. A click reports no
;;; value, so a view's own tree does not change when it fires: two trees on
;;; the same commit are equal. The log is not shown, so an applied event is
;;; no commit (UD decision 11).

(defstruct (desk (:constructor make-desk ()))
  "The model of the driver's program."
  (label 0 :type (integer 0))           ; COMMIT-PLAIN: another prop of the node
  (handler 0 :type (integer 0))         ; COMMIT-HANDLER: the prop holding the handler
  (mount 0 :type (integer 0))           ; COMMIT-REMOUNT: the node's key, so its handle
  (pending nil :type boolean)           ; COMMIT-ASK: the request is mounted
  (cancels 0 :type (integer 0))         ; cancel forms seen
  (log '() :type list))                 ; (view . payload) per handler message, newest first

(defclass desk-program () ()
  (:documentation "The program the driver runs: its model is a DESK."))

(defmethod ui:ui-init ((program desk-program))
  (make-desk))

(defmethod ui:ui-view ((program desk-program) model)
  (ui:window
   (list* (ui:button (format nil "Press ~d" (desk-label model))
                     :key (format nil "node-~d" (desk-mount model))
                     :on-click (list :pressed (desk-handler model)))
          (when (desk-pending model)
            (list (ui:alert "Sure?" :key "ask" :buttons '(("Yes" . :yes)) :on-close :asked))))
   :key "main"))

(defmethod ui:ui-update ((program desk-program) model message)
  (let ((next (copy-desk model)))
    (cond ((eq message :commit-plain) (incf (desk-label next)))
          ((eq message :commit-handler) (incf (desk-handler next)))
          ((eq message :commit-remount) (incf (desk-mount next)))
          ((eq message :commit-ask) (setf (desk-pending next) t))
          ;; the handler's message, (:pressed generation payload): logged with its view
          ((and (consp message) (eq :pressed (first message)))
           (push (cons ui:*ui-event-view* (third message)) (desk-log next)))
          ;; the cancel form of the alert (UD "Giving a view up"): the request comes down
          ((equal message '(:asked :cancelled :detached))
           (incf (desk-cancels next))
           (setf (desk-pending next) nil))
          (t (error 'sp:spec-error
                    :message (format nil "headless driver: its program got the message ~s"
                                     message))))
    (values next nil)))

;;; ---- A replay, and the driver ----

(defclass replay ()
  ((run :initarg :run :reader replay-run
        :documentation "The headless run.")
   (views :initform '() :accessor replay-views
          :documentation "Alist id -> the scripted views attached under it, first attached first.")
   (fired :initform '() :accessor replay-fired
          :documentation "Alist id -> how many events the driver fired on that view.")
   (refusals :initform '() :accessor replay-refusals
             :documentation "(id . condition) for each attach of a given-up id the run refused.")
   (last-results :initform '() :accessor replay-last-results
                 :documentation "The statuses the last action was answered, in order.")
   (last-frame :initform :no-frame :accessor replay-last-frame
               :documentation "The frame the last action was answered."))
  (:documentation "One replay: the system under test MBT-INIT returns."))

(defclass headless-driver (mbt:mbt-driver)
  ((commit-history :initarg :commit-history :reader driver-commit-history
                   :documentation "The run's :COMMIT-HISTORY.")
   (away-timeout :initarg :away-timeout :reader driver-away-timeout
                 :documentation "The run's :AWAY-TIMEOUT, in seconds of the virtual clock.")
   (replay :initform nil :accessor driver-replay
           :documentation "The current REPLAY, or NIL."))
  (:documentation "A SPEC-PROTOCOL.MBT:MBT-DRIVER that replays UI-RUN-MODEL traces against a
headless ui-protocol run and its scripted views."))

(defun make-headless-driver (&key (commit-history (instance-const 'model:history))
                               (away-timeout 60))
  "A HEADLESS-DRIVER. COMMIT-HISTORY is how many commits the run keeps (default: the
instance's HISTORY); AWAY-TIMEOUT the seconds of the virtual clock after which the
run gives an away view up."
  (check-type commit-history (integer 0))
  (check-type away-timeout (real (0)))
  (make-instance 'headless-driver :commit-history commit-history :away-timeout away-timeout))

(defun driver-run (driver)
  "The headless run of DRIVER's current replay, or NIL."
  (let ((replay (driver-replay driver)))
    (and replay (replay-run replay))))

(defun first-view (replay id)
  "The scripted view first attached under ID in REPLAY, or NIL."
  (first (cdr (assoc id (replay-views replay) :test #'equal))))

(defun driver-view (driver id)
  "The scripted view (STACK-UI-HEADLESS:HEADLESS-VIEW) first attached under ID in
DRIVER's current replay, or NIL."
  (let ((replay (driver-replay driver)))
    (and replay (first-view replay id))))

(defgeneric driver-stop (driver)
  (:documentation "Stop the run of DRIVER's current replay and forget the replay. Returns NIL; does
nothing without a run. Call it on the thread that called MBT-INIT.")
  (:method ((driver headless-driver))
    (let ((replay (shiftf (driver-replay driver) nil)))
      (when (and replay (ui:ui-run-live-p (replay-run replay)))
        (ui:ui-stop (replay-run replay))))
    nil))

(defmethod mbt:mbt-init ((driver headless-driver) state)
  (declare (ignore state))
  (driver-stop driver)
  (setf (driver-replay driver)
        (make-instance 'replay
                       :run (hl:make-headless-ui (make-instance 'desk-program)
                                                 :commit-history (driver-commit-history driver)
                                                 :away-timeout (driver-away-timeout driver)))))

;;; ---- Actions ----

(defun pick (picks name)
  (cdr (assoc name picks)))

(defun first-views (replay)
  "The first scripted view of each id, in attach order."
  (mapcar #'second (reverse (replay-views replay))))

(defun all-views (replay)
  "Every scripted view of REPLAY."
  (loop for (nil . views) in (reverse (replay-views replay)) append views))

(defun acting-view (replay action id)
  "The view that acts for ID: the first one attached under it."
  (or (first-view replay id)
      (error 'sp:spec-error
             :message (format nil "headless driver: ~a on view ~s, which never attached"
                              action id))))

(defun node-key-path (driver view)
  "The key path of the node with the handler, in VIEW's own tree."
  (destructuring-bind (&optional class key props children)
      (first (driver-view-tree driver view))
    (declare (ignore class props))
    (let ((node (find 'ui:button children :key #'first)))
      (unless node
        (error 'sp:spec-error
               :message (format nil "headless driver: ~s shows no node to fire at" view)))
      (list key (second node)))))

(defgeneric driver-view-options (driver id)
  (:documentation "What the view ID is attached with: a plist of :CLASS, :ROOT and :PRINCIPAL.")
  (:method ((driver headless-driver) id)
    (declare (ignore id))
    '()))

(defgeneric driver-attach (driver run id)
  (:documentation "Attach a view to RUN under ID, with the DRIVER-VIEW-OPTIONS. Returns the view, an object
the other generic functions of DRIVER take. A UI-ERROR when the run refuses it.")
  (:method ((driver headless-driver) run id)
    (apply #'hl:make-headless-view run :id id (driver-view-options driver id))))

(defgeneric driver-drop (driver view)
  (:documentation "The link of VIEW drops.")
  (:method ((driver headless-driver) view)
    (hl:headless-view-drop view)))

(defgeneric driver-return (driver view)
  (:documentation "VIEW's link is back: it takes its frame and sends its outbox. Returns the results
of the outbox, in order; refused ones when the run gave the view up.")
  (:method ((driver headless-driver) view)
    (hl:headless-view-return view)))

(defgeneric driver-close (driver view)
  (:documentation "VIEW is closed for good.")
  (:method ((driver headless-driver) view)
    (hl:headless-view-close view)))

(defgeneric driver-fire (driver view key-path event &rest payload)
  (:documentation "A person makes EVENT with PAYLOAD at KEY-PATH of VIEW. Returns the result.")
  (:method ((driver headless-driver) view key-path event &rest payload)
    (apply #'hl:headless-view-fire view key-path event payload)))

(defgeneric driver-resend (driver view id)
  (:documentation "VIEW sends its event ID again. Returns the result it gets.")
  (:method ((driver headless-driver) view id)
    (hl:headless-view-resend view id)))

(defgeneric driver-view-commit (driver view)
  (:documentation "The commit VIEW has.")
  (:method ((driver headless-driver) view)
    (hl:headless-view-commit view)))

(defgeneric driver-view-tree (driver view)
  (:documentation "VIEW's own tree, in the shape of STACK-UI-HEADLESS:UI-SNAPSHOT.")
  (:method ((driver headless-driver) view)
    (hl:headless-view-snapshot view)))

(defgeneric driver-view-frames (driver view)
  (:documentation "The frames VIEW took, oldest first, (kind ops commit) each.")
  (:method ((driver headless-driver) view)
    (hl:headless-view-frames view)))

(defgeneric driver-view-outbox (driver view)
  (:documentation "The events that wait for VIEW's link, in order, plists with :ID.")
  (:method ((driver headless-driver) view)
    (hl:headless-view-outbox view)))

(defgeneric driver-view-results (driver view)
  (:documentation "The results VIEW holds, oldest first, plists as UI-DELIVER returns them.")
  (:method ((driver headless-driver) view)
    (hl:headless-view-results view)))

(defgeneric driver-settle (driver run)
  (:documentation "Run the batch an action left, and let every view take what it is sent.")
  (:method ((driver headless-driver) run)
    (hl:ui-step run)))

(defun next-event (replay id)
  "The id of the event view ID fires next: one more than the events it fired."
  (let ((cell (or (assoc id (replay-fired replay) :test #'equal)
                  (first (push (cons id 0) (replay-fired replay))))))
    (incf (cdr cell))))

(defun attach-first (driver replay id)
  (let ((view (driver-attach driver (replay-run replay) id)))
    (push (list id view) (replay-views replay))))

(defun attach-again (driver replay action id)
  "A given-up id attaches again. The run refusing it (a UI-ERROR) is the contract; a
second scripted view is kept after the first, which stays the one that acts."
  (let ((cell (or (assoc id (replay-views replay) :test #'equal)
                  (error 'sp:spec-error
                         :message (format nil "headless driver: ~a on view ~s, which never attached"
                                          action id)))))
    (handler-case (driver-attach driver (replay-run replay) id)
      (ui:ui-error (refusal)
        (push (cons id refusal) (replay-refusals replay)))
      (:no-error (view)
        (setf (cdr cell) (append (cdr cell) (list view)))))))

(defun perform (driver replay action picks)
  "Do ACTION on the run or on a view. Returns the results it was answered, as the view
gave them. An action the driver does not know is a SPEC-ERROR."
  (let ((run (replay-run replay))
        (v (pick picks :v)))
    (flet ((view () (acting-view replay action v))
           (none (&rest values) (declare (ignore values)) '()))
      (cond ((string= action "attachView") (none (attach-first driver replay v)))
            ((string= action "dropView") (none (driver-drop driver (view))))
            ((string= action "returnView") (driver-return driver (view)))
            ((string= action "closeView") (none (driver-close driver (view))))
            ((string= action "fireEvent")
             (let ((view (view)))
               (list (driver-fire driver view (node-key-path driver view) :click
                                  (next-event replay v)))))
            ((string= action "resendEvent")
             (list (driver-resend driver (view) (pick picks :id))))
            ((string= action "expireAway")
             (none (hl:ui-advance run (ui:ui-run-away-timeout run))))
            ((or (string= action "reattachView") (string= action "reattachFresh"))
             (none (attach-again driver replay action v)))
            ((string= action "commitPlain") (none (ui:ui-send :commit-plain run)))
            ((string= action "commitHandler") (none (ui:ui-send :commit-handler run)))
            ((string= action "commitRemount") (none (ui:ui-send :commit-remount run)))
            ((string= action "commitAsk") (none (ui:ui-send :commit-ask run)))
            (t (error 'sp:spec-error
                      :message (format nil "headless driver: unmapped action ~a" action)))))))

;;; ---- What an action was answered ----

(defun result-status (result)
  "The model's name for RESULT, a result plist of ui-protocol. A status or a reason
the model has no name for stays itself, so it differs from every model value."
  (let ((status (getf result :status))
        (reason (getf result :reason)))
    (case status
      ((:applied :queued) status)
      (:refused (case reason
                  (:gone :refused-gone)
                  (:stale :refused-stale)
                  (:detached :refused-detached)
                  (t reason)))
      (t status))))

(defun frame-marks (driver replay)
  "(view . frames received so far) for the first views of REPLAY."
  (mapcar (lambda (view) (cons view (length (driver-view-frames driver view))))
          (first-views replay)))

(defun frame-answer (driver replay marks)
  "The frame the first views of REPLAY received since MARKS, in the model's names:
none, one with ops, one with the tree. Anything else is the kinds as received."
  (let ((kinds (loop for view in (first-views replay)
                     append (mapcar #'first
                                    (nthcdr (or (cdr (assoc view marks)) 0)
                                            (driver-view-frames driver view))))))
    (cond ((null kinds) :no-frame)
          ((rest kinds) (apply #'sp:make-seq kinds))
          (t (case (first kinds)
               (:ops :ops-frame)
               (:tree :tree-frame)
               (t (first kinds)))))))

;;; ---- The tree comparison ----

(defun check-trees (driver replay action state)
  "Every view on the run's commit shows the run's tree. A difference is a
SPEC-CONFORMANCE-DIVERGENCE on the variable tree, with the restart CONTINUE."
  (let* ((run (replay-run replay))
         (commit (ui:ui-run-commit run))
         (tree (hl:ui-snapshot run)))
    (loop for (id . views) in (replay-views replay)
          do (dolist (view views)
               (when (eql commit (driver-view-commit driver view))
                 (let ((own (driver-view-tree driver view)))
                   (unless (equal tree own)
                     (restart-case
                         (error 'sp:spec-conformance-divergence
                                :step-index (itf:state-index state)
                                :action action
                                :variable "tree"
                                :expected (list :view id :commit commit :tree tree)
                                :actual (list :view id :commit commit :tree own))
                       (continue ()
                         :report "Ignore this view's tree and keep replaying."
                         nil)))))))))

(defmethod mbt:mbt-apply ((driver headless-driver) (replay replay) action picks state)
  (let ((marks (frame-marks driver replay)))
    (setf (replay-last-results replay) '()
          (replay-last-frame replay) :no-frame)
    (let ((results (perform driver replay action picks)))
      ;; read before the batch: the frames of a commit are not an answer
      (setf (replay-last-results replay) (mapcar #'result-status results)
            (replay-last-frame replay) (frame-answer driver replay marks))))
  (driver-settle driver (replay-run replay))
  (check-trees driver replay action state)
  replay)

;;; ---- Observation ----

(defun view-map (function)
  "The map view id -> (FUNCTION id), total over the instance's views."
  (apply #'sp:make-map (mapcar (lambda (id) (cons id (funcall function id))) (view-ids))))

(defun view-results (driver view)
  "The map event id -> the first result VIEW got for it; :NO-RESULT without one."
  (let ((results (and view (driver-view-results driver view))))
    (apply #'sp:make-map
           (mapcar (lambda (id)
                     (let ((result (find id results :key (lambda (r) (getf r :id)))))
                       (cons id (if result (result-status result) :no-result))))
                   (event-ids)))))

(defmethod mbt:mbt-observe ((driver headless-driver) (replay replay))
  (let* ((run (replay-run replay))
         (model (ui:ui-model run))
         (log (reverse (desk-log model))))
    (flet ((of-view (id function default)
             (let ((view (first-view replay id)))
               (if view (funcall function driver view) default))))
      (list (cons "commit" (ui:ui-run-commit run))
            (cons "pending" (desk-pending model))
            (cons "cancels" (desk-cancels model))
            (cons "link" (view-map (lambda (id) (ui:ui-view-link run id))))
            (cons "viewCommit" (view-map (lambda (id) (of-view id #'driver-view-commit 0))))
            (cons "outbox"
                  (view-map (lambda (id)
                              (apply #'sp:make-seq
                                     (mapcar (lambda (event) (getf event :id))
                                             (of-view id #'driver-view-outbox '()))))))
            (cons "results" (view-map (lambda (id) (view-results driver (first-view replay id)))))
            (cons "applied"
                  (view-map (lambda (id)
                              (apply #'sp:make-seq
                                     (loop for (view . payload) in log
                                           when (equal view id) collect payload)))))
            (cons "lastResults" (apply #'sp:make-seq (replay-last-results replay)))
            (cons "lastFrame" (replay-last-frame replay))))))
