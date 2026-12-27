(in-package #:ui-spec.wire)

;;; What a MESSAGE-DRIVER does for each action, and what it observes.

(defmethod mbt:mbt-init ((driver message-driver) state)
  (declare (ignore state))
  (driver:driver-stop driver)
  (let ((replay (make-instance 'exchange-replay :view (wire:make-wire-view :id 1))))
    (start-run driver replay)
    (setf (message-driver-replay driver) replay)))

(defmethod driver:driver-stop ((driver message-driver))
  (let ((replay (shiftf (message-driver-replay driver) nil)))
    (when (and replay (ui:ui-run-live-p (exchange-run replay)))
      (ui:ui-stop (exchange-run replay))))
  nil)

;;; ---- The messages ----

(defun number-in (text)
  (if text (parse-integer text) 0))

(defun message (tag &key (run 0) (commit 0) (from 0) (seen 0) (title 0) (node -1) events answers)
  "A message in the model's one shape."
  (sp:rec :tag tag :of-run run :commit commit :from from :seen seen :title title :node node
          :events (apply #'sp:make-seq events) :answers (apply #'sp:make-seq answers)))

(defun run-number-in (run-id)
  (if run-id (parse-integer run-id :start (length "run-")) 0))

(defun verdict-of (result)
  (let ((status (getf result :status)) (reason (getf result :reason)))
    (case status
      (:applied :applied)
      (:refused (case reason
                  (:gone :refused-gone) (:stale :refused-stale) (:acked :refused-acked)
                  (t reason)))
      (t status))))

(defun answers-in (results)
  (loop for result in results
        collect (sp:rec :id (getf result :id) :verdict (verdict-of result))))

(defun birth-of (replay handle)
  (gethash (cons (exchange-run-number replay) handle) (exchange-births replay) :no-button))

(defun told-by (replay ops nothing)
  "What OPS say of the title and of the button, as two values; NOTHING for a button they do not
mention. Remembers which button each new handle is."
  (let ((title 0) (node nothing))
    (dolist (op ops (values title node))
      (destructuring-bind (kind &optional handle what props &rest more) op
        (declare (ignore more))
        (case kind
          (:create (case what
                     (ui:window (setf title (number-in (cdr (assoc :title props)))))
                     (ui:button (setf node (number-in (cdr (assoc :label props)))
                                      (gethash (cons (exchange-run-number replay) handle)
                                               (exchange-births replay))
                                      node))))
          (:set (when (eq what :title) (setf title (number-in props))))
          (:destroy (unless (eq :no-button (birth-of replay handle)) (setf node 0))))))))

(defun message-of (replay text)
  "TEXT, a message in flight, as the model has it."
  (destructuring-bind (&key type run commit from (seen 0) kind ops results events &allow-other-keys)
      (wire:decode-message text)
    (case type
      (:hello (message :hello :run (run-number-in run) :commit (or commit 0)))
      (:welcome (message :welcome :run (run-number-in run)))
      (:ack (message :ack :commit (or commit 0) :seen (or results 0)))
      (:resync (message :resync :commit (or commit 0)))
      (:results (message :results :answers (answers-in results)))
      (:events (message :events
                        :events (loop for event in events
                                      collect (sp:rec :id (getf event :id) :made (or (getf event :commit) 0)
                                                      :aimed (birth-of replay (getf event :handle))))))
      (:frame (multiple-value-bind (title node) (told-by replay ops (if (eq kind :tree) 0 -1))
                (message kind :commit commit :from (or from 0) :seen seen :title title :node node)))
      (t type))))

(defun messages-in (replay hose)
  (apply #'sp:make-seq (and hose (mapcar (lambda (text) (message-of replay text)) (hose-inbox hose)))))

;;; ---- Actions ----

(defun run-hose (replay)
  "The run's end of the channel, or NIL."
  (and (exchange-hose replay) (hose-peer (exchange-hose replay))))

(defun results-in (texts)
  "The results in TEXTS, messages to the view, in order."
  (loop for text in texts
        for message = (wire:decode-message text)
        when (eq :results (getf message :type)) append (getf message :results)))

(defun pump-run-end (replay)
  "The run end reads what waits. Its results are the answers of the action."
  (let ((before (length (hose-inbox (exchange-hose replay)))))
    (setf (hose-held-p (run-hose replay)) nil)
    (wire:wire-pump (exchange-connection replay))
    (setf (hose-held-p (run-hose replay)) t
          (exchange-answers replay)
          (answers-in (results-in (nthcdr before (hose-inbox (exchange-hose replay))))))))

(defun pump-view-end (replay)
  "The view end reads what waits."
  (setf (exchange-told replay)
        (append (exchange-told replay)
                (mapcar (lambda (result) (getf result :id))
                        (results-in (hose-inbox (exchange-hose replay))))))
  (wire:wire-view-pump (exchange-view replay)))

(defun settle-run (replay)
  "The batch of the run. What it has for the view is written, and nothing is read."
  (hl:ui-step (exchange-run replay))
  (when (exchange-connection replay)
    (wire:wire-pump (exchange-connection replay))
    (setf (exchange-view-id replay)
          (or (wire:wire-connection-view (exchange-connection replay)) (exchange-view-id replay)))))

(defun break-channel (replay)
  (let ((hose (shiftf (exchange-hose replay) nil)))
    (when hose
      (cut-hose hose)
      (wire:wire-pump (exchange-connection replay))
      (wire:wire-view-pump (exchange-view replay))
      (setf (exchange-connection replay) nil))))

(defun lose-newest (hose)
  (let ((text (first (last (hose-inbox hose)))))
    (unless (and text (eq :frame (getf (wire:decode-message text) :type)))
      (error 'sp:spec-error :message "message driver: the newest message is no frame"))
    (setf (hose-inbox hose) (butlast (hose-inbox hose)))))

(defun dial-again (replay)
  "The view says hello on a new channel."
  (multiple-value-bind (run-end view-end) (make-hose)
    (setf (hose-held-p run-end) t
          (exchange-hose replay) view-end
          (exchange-connection replay) (wire:wire-accept (exchange-endpoint replay) run-end))
    (wire:wire-view-connect (exchange-view replay) view-end)))

(defun leak-p (replay)
  "True when a message on its way to the view has the value of the secret field."
  (and (exchange-hose replay)
       (some (lambda (text) (search *secret-mark* text)) (hose-inbox (exchange-hose replay)))
       t))

(defmethod mbt:mbt-apply ((driver message-driver) (replay exchange-replay) action picks state)
  (declare (ignore state))
  (let ((run (exchange-run replay)) (view (exchange-view replay)))
    (setf (exchange-answers replay) '())
    (flet ((is (name) (string= action name))
           (say (message) (ui:ui-send message run)))
      (cond ((is "connect") (dial-again replay))
            ((is "cut") (break-channel replay))
            ((is "loseFrame") (lose-newest (exchange-hose replay)))
            ((is "pumpRun") (pump-run-end replay))
            ((is "pumpView") (pump-view-end replay))
            ((is "fire")
             (wire:wire-view-fire view '("main" "go") :click (incf (exchange-fired replay))))
            ((is "resend") (wire:wire-view-resend view (cdr (assoc :i picks))))
            ((is "forget"))
            ((is "commitTitle") (say (list :title (1+ (ui:ui-run-commit run)))))
            ((is "toggleNode") (say :toggle))
            ((is "commitSecret") (say :secret))
            ((is "restartRun") (break-channel replay) (start-run driver replay))
            (t (error 'sp:spec-error
                      :message (format nil "message driver: unmapped action ~a" action)))))
    (settle-run replay)
    (when (leak-p replay) (setf (exchange-leaked-p replay) t))
    replay))

;;; ---- Observation ----

(defun event-map (function)
  (sp:map-by (sp:int-range 1 (wire-const 'model:max-events)) function))

(defmethod mbt:mbt-observe ((driver message-driver) (replay exchange-replay))
  (let* ((run (exchange-run replay)) (view (exchange-view replay))
         (window (first (wire:wire-view-tree view)))
         (button (find 'ui:button (fourth window) :key #'first))
         (waiting (mapcar (lambda (event) (getf event :id)) (wire:wire-view-outbox view)))
         (results (wire:wire-view-results view))
         ;; the frames first: they say which button a handle is
         (to-view (messages-in replay (exchange-hose replay))))
    (multiple-value-bind (acked-commit acked) (wire:wire-view-acked (exchange-endpoint replay) (exchange-view-id replay))
      (flet ((result (id) (find id results :key (lambda (result) (getf result :id)))))
        (list (cons "runId" (exchange-run-number replay))
              (cons "commit" (ui:ui-run-commit run))
              (cons "link" (or (ui:ui-view-link run (exchange-view-id replay)) :detached))
              (cons "acked" (or acked 0))
              (cons "ackedCommit" (or acked-commit 0))
              (cons "toView" to-view)
              (cons "toRun" (messages-in replay (run-hose replay)))
              (cons "viewLink" (wire:wire-view-link view))
              (cons "viewRun" (run-number-in (wire:wire-view-run-id view)))
              (cons "viewCommit" (or (wire:wire-view-commit view) 0))
              (cons "viewTitle" (number-in (cdr (assoc :title (third window)))))
              (cons "viewNode" (number-in (cdr (assoc :label (third button)))))
              (cons "status" (event-map (lambda (id)
                                          (cond ((member id waiting) :waiting)
                                                ((result id) :answered)
                                                ((<= id (exchange-fired replay)) :sent)
                                                (t :unused)))))
              (cons "verdict" (event-map (lambda (id)
                                           (let ((result (result id)))
                                             (cond ((null result) :no-verdict)
                                                   ((member id (exchange-told replay)) (verdict-of result))
                                                   (t :local-gone))))))
              (cons "times" (event-map (lambda (id) (gethash id (exchange-times replay) 0))))
              (cons "answers" (apply #'sp:make-seq (exchange-answers replay)))
              (cons "leaked" (exchange-leaked-p replay)))))))
