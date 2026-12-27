(in-package #:ui-spec.wire)

;;; UI-SPEC:UI-RUN-MODEL traces with ui-wire between the run and each view. An
;;; operation is over when nothing is in flight.
;;;
;;; Two answers differ in form on the wire, and are put back into the terms of
;;; the UD contract here:
;;; - a resend of an acknowledged event is refused :ACKED (UW "Acks"). The view
;;;   holds the result, so the result of a resend is the one the view holds;
;;; - a view the run gave up is refused at its hello, so its outbox is never
;;;   sent. That refusal is the answer to each event that waited.

(define-condition not-on-the-wire (sp:spec-error) ()
  (:documentation "A trace has a step that no view behind a channel can take: a view without a link
sends an event again (UI-SPEC:UI-RUN-MODEL), or a drop names a node the view does not show
(UI-SPEC.DROPS:UI-DROPS-MODEL). In one image it can. What came before the step conformed."))

(defclass wire-driver (driver:headless-driver)
  ((endpoint :initform nil :accessor driver-endpoint
             :documentation "The wire endpoint of the current run, or NIL.")
   (clients :initform '() :accessor driver-clients))
  (:documentation "A HEADLESS-DRIVER whose views are WIRE-VIEWs behind a channel."))

(defun make-wire-driver (&key (commit-history (cdr (assoc 'ui-spec:history (mbt:instance-consts 'ui-spec:ui-run-model))))
                           (away-timeout 60))
  "A WIRE-DRIVER. The keys are those of MAKE-HEADLESS-DRIVER."
  (make-instance 'wire-driver :commit-history commit-history :away-timeout away-timeout))

(defclass client ()
  ((view :initarg :view :reader client-view)
   (id :initarg :id :reader client-id)
   (run :initarg :run :reader client-run)
   (channel :initform nil :accessor client-channel)
   (connection :initform nil :accessor client-connection)
   (refusals :initform '() :accessor client-refusals
             :documentation "A result for each event the refusal of a given-up view answered."))
  (:documentation "A wire view, and the run end of its channel."))

(defun endpoint-of (driver run)
  (let ((endpoint (driver-endpoint driver)))
    (if (and endpoint (eq run (wire:wire-endpoint-run endpoint)))
        endpoint
        (setf (driver-clients driver) '()
              (driver-endpoint driver) (wire:make-wire-endpoint run)))))

(defun exchange (client)
  "Pump both ends until nothing is in flight."
  (loop until (zerop (+ (wire:wire-pump (client-connection client))
                        (wire:wire-view-pump (client-view client))))))

(defun dial (driver client)
  "CLIENT's view says hello on a new channel. True when the run took it."
  (multiple-value-bind (run-end view-end) (make-hose)
    (setf (client-channel client) view-end
          (client-connection client) (wire:wire-accept (endpoint-of driver (client-run client)) run-end))
    (wire:wire-view-connect (client-view client) view-end)
    (handler-case (progn (exchange client) t)
      (wire:wire-refused () nil))))

(defun result-of (client id)
  (find id (wire:wire-view-results (client-view client)) :key (lambda (result) (getf result :id))))

(defun given-up-p (client)
  (eq :detached (wire:wire-view-link (client-view client))))

(defmethod driver:driver-attach ((driver wire-driver) run id)
  (let ((client (make-instance 'client :view (apply #'wire:make-wire-view :id id (driver:driver-view-options driver id)) :id id :run run)))
    (unless (dial driver client)
      (error 'ui:ui-error :message (format nil "the wire refused the view ~s" id)))
    (push client (driver-clients driver))
    client))

(defmethod driver:driver-drop ((driver wire-driver) client)
  (cut-hose (client-channel client))
  (exchange client))

(defmethod driver:driver-return ((driver wire-driver) client)
  (let ((waiting (mapcar (lambda (event) (getf event :id)) (driver:driver-view-outbox driver client))))
    (if (and (not (given-up-p client)) (dial driver client))
        (mapcar (lambda (id) (result-of client id)) waiting)
        (let ((refusals (loop for id in waiting
                              collect (list :id id :status :refused :reason :detached))))
          (setf (client-refusals client) (append (client-refusals client) refusals))
          refusals))))

(defmethod driver:driver-close ((driver wire-driver) client)
  (let ((away (eq :away (wire:wire-view-link (client-view client)))))
    (wire:wire-view-close (client-view client))
    ;; no channel to say bye on: the program closes the view
    (if away
        (ui:ui-detach-view (client-run client) (client-id client))
        (exchange client))))

(defmethod driver:driver-fire ((driver wire-driver) client key-path event &rest payload)
  (let ((answer (apply #'wire:wire-view-fire (client-view client) key-path event payload)))
    (cond ((eq :sent (getf answer :status))
           (exchange client)
           (result-of client (getf answer :id)))
          (t answer))))

(defmethod driver:driver-resend ((driver wire-driver) client id)
  (unless (eq :connected (wire:wire-view-link (client-view client)))
    (error 'not-on-the-wire
           :message (format nil "the view ~s has no channel to send its event ~s again on"
                            (client-id client) id)))
  (wire:wire-view-resend (client-view client) id)
  (exchange client)
  (result-of client id))

(defmethod driver:driver-view-commit ((driver wire-driver) client)
  (wire:wire-view-commit (client-view client)))

(defmethod driver:driver-view-tree ((driver wire-driver) client)
  (wire:wire-view-tree (client-view client)))

(defmethod driver:driver-view-frames ((driver wire-driver) client)
  (wire:wire-view-frames (client-view client)))

(defmethod driver:driver-view-outbox ((driver wire-driver) client)
  (unless (client-refusals client)
    (wire:wire-view-outbox (client-view client))))

(defmethod driver:driver-view-results ((driver wire-driver) client)
  (append (wire:wire-view-results (client-view client)) (client-refusals client)))

(defmethod driver:driver-settle ((driver wire-driver) run)
  (hl:ui-step run)
  (mapc #'exchange (driver-clients driver)))
