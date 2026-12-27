(in-package #:ui-spec.wire)

;;; UI-WIRE-MODEL traces against ui-wire: one run end, one view end, and a hose
;;; whose ends read only when the trace pumps them.
;;;
;;; The messages in flight are compared as the model has them. Handles are the
;;; run's own, so a button is told by its birth, which its label has.
;;;
;;; FORGET does nothing here: ui-protocol has no way to make a run forget a
;;; result, and the model says that nobody outside can tell.

(defstruct (post (:constructor make-post ()))
  "The model of the program."
  (title 1 :type integer)
  (node 1 :type integer)
  (births 1 :type integer)
  (secret 0 :type integer))

(defclass post-program ()
  ((clicked :initarg :clicked :reader program-clicked
            :documentation "Called with the event id of each click.")
   (secret :initarg :secret :reader program-secret-p
           :documentation "True: the secret field is marked as one."))
  (:documentation "The program of the message driver: a title, a button, a secret field."))

(defparameter *secret-mark* "s3cret-" "What the value of the secret field starts with.")

(defmethod ui:ui-init ((program post-program))
  (values (make-post) nil))

(defmethod ui:ui-view ((program post-program) model)
  (ui:window (append (unless (zerop (post-node model))
                       (list (ui:button (princ-to-string (post-node model)) :key "go"
                                                                            :on-click '(:clicked))))
                     (list (ui:text-input "secret" :key "secret" :a11y (when (program-secret-p program) '(:secret t)) :on-change :typed
                                                   :value (format nil "~a~d" *secret-mark* (post-secret model)))))
             :key "main" :title (princ-to-string (post-title model))))

(defmethod ui:ui-update ((program post-program) model message)
  (let ((next (copy-post model)))
    (cond ((eq message :toggle)
           (setf (post-node next) (if (zerop (post-node next)) (incf (post-births next)) 0)))
          ((eq message :secret) (incf (post-secret next)))
          ((and (consp message) (eq :title (first message))) (setf (post-title next) (second message)))
          ((and (consp message) (eq :clicked (first message)))
           (funcall (program-clicked program) (second message)))
          (t (error 'sp:spec-error
                    :message (format nil "message driver: its program got the message ~s" message))))
    (values next nil)))

;;; ---- The driver ----

(defclass message-driver (mbt:mbt-driver)
  ((commit-history :initarg :commit-history :reader message-driver-history)
   (secret :initarg :secret :reader message-driver-secret-p)
   (replay :initform nil :accessor message-driver-replay))
  (:documentation "A SPEC-PROTOCOL.MBT:MBT-DRIVER that replays UI-WIRE-MODEL traces against the two
ends of ui-wire."))

(defun wire-const (name)
  (cdr (assoc name (mbt:instance-consts 'model:ui-wire-model))))

(defun make-message-driver (&key (commit-history (wire-const 'model:history)) (secret t))
  "A MESSAGE-DRIVER. COMMIT-HISTORY is the run's. SECRET NIL: the program does not mark its secret
field as one, which is what a test of the driver wants to see caught."
  (make-instance 'message-driver :commit-history commit-history :secret secret))

(defclass exchange-replay ()
  ((view :initarg :view :reader exchange-view)
   (run :initform nil :accessor exchange-run)
   (run-number :initform 0 :accessor exchange-run-number)
   (endpoint :initform nil :accessor exchange-endpoint)
   (connection :initform nil :accessor exchange-connection)
   (view-id :initform 1 :accessor exchange-view-id
            :documentation "What the run calls the view. A hello that names another run is a new view
to it, under a new id when it has one of the old id.")
   (hose :initform nil :accessor exchange-hose :documentation "The view's end, or NIL while away.")
   (births :initform (make-hash-table :test 'equal) :reader exchange-births
           :documentation "(run . handle) -> which birth of the button it is.")
   (times :initform (make-hash-table) :reader exchange-times)
   (fired :initform 0 :accessor exchange-fired)
   (told :initform '() :accessor exchange-told
         :documentation "The ids the view took a result of the run for. Any other result it holds is
its own: a view and a run say :GONE alike.")
   (answers :initform '() :accessor exchange-answers)
   (leaked :initform nil :accessor exchange-leaked-p))
  (:documentation "One replay of a UI-WIRE-MODEL trace."))

(defun start-run (driver replay)
  (when (exchange-run replay) (ui:ui-stop (exchange-run replay)))
  (let ((program (make-instance 'post-program
                                :secret (message-driver-secret-p driver)
                                :clicked (lambda (id) (incf (gethash id (exchange-times replay) 0))))))
    (setf (exchange-run replay)
          (hl:make-headless-ui program :commit-history (message-driver-history driver))
          (exchange-endpoint replay)
          (wire:make-wire-endpoint (exchange-run replay)
                                   :run-id (format nil "run-~d" (incf (exchange-run-number replay))))
          (exchange-connection replay) nil)))
