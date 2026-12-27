(in-package #:ui-spec.headless)

;;; Replays UI-DROPS-MODEL traces against ui-protocol: a headless run of a program
;;; with two cards and a bin, a guest's view of everything and a keeper's view of
;;; the desk. Everything is read back: the trees from the run and the views, the
;;; results as they were answered, and what the program heard from its own log.
;;;
;;; A birth of the model is in the label of its node, "card/birth", so the tree of
;;; the run and that of a view say which node they have. The handles are the run's
;;; own; the driver notes the one of each birth as it is mounted.
;;;
;;; HEADLESS-VIEW-FIRE names no source, so the drops of a headless view go through
;;; UI-DELIVER, and wait here while the view is away.

(defun drops-const (name)
  "The value of the constant NAME in the instance of UI-DROPS-MODEL the traces come from."
  (cdr (assoc name (mbt:instance-consts 'drops:ui-drops-model))))

(defun driver-drops-history ()
  "How many commits the run of UI-DROPS-MODEL keeps."
  (drops-const 'drops:history))

;;; ---- The program ----

(defstruct (yard (:constructor make-yard ()))
  "The model of the program: the births of nodes 1 to 3 (0: not there), the cards
switched off, the bin's place, and what was dropped, newest first."
  (births 3 :type integer)
  (at (list 1 2 3) :type list)
  (off '() :type list)
  (spot :desk :type (member :desk :vault))
  (taken '() :type list))

(defclass yard-program ()
  ((sender :initform nil :accessor yard-sender
           :documentation "Who drops when it is no view: the driver says so before it lets it."))
  (:documentation "The program the drops driver runs: its model is a YARD."))

(defmethod ui:ui-init ((program yard-program))
  (values (make-yard) nil))

(defun drop-payload (card)
  "What the node CARD drags; the payload of no node for 0."
  (if (zerop card) "a text" (format nil "card ~d" card)))

(defun payload-card (payload)
  (or (position payload '(0 1 2 3) :key #'drop-payload :test #'equal) payload))

(defun yard-node (model n &rest options)
  "Node N of the yard in a list; NIL while it is not there."
  (let ((birth (nth (1- n) (yard-at model))))
    (unless (zerop birth)
      (list (apply #'ui:button (format nil "~d/~d" n birth)
                   :key (ui:run-key (format nil "~d/~d" n birth))
                   :enabled (not (member n (yard-off model)))
                   :drag (drop-payload n) options)))))

(defmethod ui:ui-view ((program yard-program) model)
  (let ((bin (yard-node model 3 :on-drop :dropped)) (spot (yard-spot model)))
    (ui:window (list (ui:stack (yard-node model 1) :key "shelf")
                     (ui:stack (append (yard-node model 2) (when (eq spot :desk) bin)) :key "desk")
                     (ui:stack (when (eq spot :vault) bin) :key "vault"))
               :key "main")))

(defmethod ui:ui-update ((program yard-program) model message)
  (let ((next (copy-yard model)))
    (flet ((mount (n birth)
             (setf (yard-at next) (substitute-if birth (constantly t) (yard-at model)
                                                 :start (1- n) :end n)))
           (birth () (incf (yard-births next))))
      (destructuring-bind (kind &optional n &rest more) message
        (declare (ignore more))
        (ecase kind
          (:remount (mount n (birth)))
          (:toggle (mount n (if (zerop (nth (1- n) (yard-at model))) (birth) 0)))
          (:switch (setf (yard-off next) (set-exclusive-or (yard-off model) (list n))))
          (:move (setf (yard-spot next) (if (eq (yard-spot model) :desk) :vault :desk)))
          (:dropped (push (cons (or ui:*ui-event-view* (yard-sender program)) (payload-card n))
                          (yard-taken next))))))
    (values next nil)))

(defparameter *locked-rule*
  '(logic:rule (:refused ?e 45 :locked)
    :- (:drop ?e ?source ?position) (:drag ?source) (not (:enabled ?source)))
  "The program's rule about drops: a card that is switched off stays where it is.")

(defun yard-access ()
  "Who may drop where: everyone on the desk, the keeper anywhere."
  (policy:make-policy
   :name "ui-spec-drops"
   :rules '((permit :id "everyone-reads" :action "read")
            (permit :id "on-the-desk" :action "drop" :resource (:glob "main/desk/*"))
            (permit :id "the-keeper" :action "drop" :when (principal "keeper")))))

;;; ---- The driver ----

(defclass drops-replay (replay)
  ((program :initarg :program :reader drops-program)
   (handles :initform (make-hash-table) :reader drops-handles
            :documentation "Birth -> the handle its node has.")
   (last-births :initform (list 1 2 3) :accessor drops-last-births
                :documentation "The last birth of nodes 1 to 3, mounted or not.")
   (waiting :initform '() :accessor drops-waiting
            :documentation "Alist view -> the drops that wait for its link, newest first."))
  (:documentation "One replay of a UI-DROPS-MODEL trace."))

(defclass drops-driver (headless-driver)
  ((view-access :initarg :view-access :initform (yard-access) :reader driver-view-access
                :documentation "The run's :VIEW-ACCESS.")
   (drop-rules :initarg :drop-rules :initform (list *locked-rule*) :reader driver-drop-rules
               :documentation "The rules a program that has some about drops is run with."))
  (:documentation "A SPEC-PROTOCOL.MBT:MBT-DRIVER that replays UI-DROPS-MODEL traces against a
headless ui-protocol run and its scripted views."))

(defun make-drops-driver (&rest keys &key (commit-history (driver-drops-history)) view-access drop-rules)
  "A DROPS-DRIVER. The defaults are what the model is a model of; another VIEW-ACCESS,
DROP-RULES or COMMIT-HISTORY is a fault that the traces must catch."
  (declare (ignore view-access drop-rules))
  (check-type commit-history (integer 0))
  (apply #'make-instance 'drops-driver
         (append keys (list :commit-history commit-history :away-timeout 60))))

(defmethod driver-view-options ((driver drops-driver) id)
  (ecase id
    (1 '(:principal "guest"))
    (2 '(:principal "keeper" :root ("main" "desk")))))

(defmethod mbt:mbt-init ((driver drops-driver) state)
  (driver-stop driver)
  (let* ((program (make-instance 'yard-program))
         (run (hl:make-headless-ui
               program
               :commit-history (driver-commit-history driver)
               :away-timeout (driver-away-timeout driver)
               :view-access (driver-view-access driver)
               ;; what agents may do is not in the model: they may act
               :agent-access :act
               ;; which of the two programs the trace is about; nothing else is taken from it
               :event-rules (append (ui:ui-event-rules)
                                    (when (itf:state-value state "ruled") (driver-drop-rules driver)))))
         (replay (make-instance 'drops-replay :run run :program program)))
    (setf (driver-replay driver) replay)
    (dolist (id (sp:set-elements (drops-const 'drops:views)))
      (push (list id (driver-attach driver run id)) (replay-views replay)))
    (note-handles replay)
    replay))

;;; ---- Which node is where ----

(defun yard-nodes (nodes)
  "The nodes of the yard in the snapshot NODES: (n birth key-path) each."
  (labels ((walk (nodes path)
             (loop for (class key props children) in nodes
                   for here = (append path (list key))
                   when (eq class 'ui:button)
                     collect (let* ((label (cdr (assoc :label props))) (slash (position #\/ label)))
                               (list (parse-integer label :end slash)
                                     (parse-integer label :start (1+ slash))
                                     here))
                   append (walk children here))))
    (walk nodes '())))

(defun births-shown (nodes)
  "The map node -> the birth of it in the snapshot NODES, 0 for none."
  (let ((there (yard-nodes nodes)))
    (sp:map-by (sp:int-range 1 3) (lambda (n) (or (second (assoc n there)) 0)))))

(defun shown-node (driver view n)
  "Node N in the tree of VIEW -> its birth and its key path, or NIL."
  (let ((found (assoc n (yard-nodes (driver-view-tree driver view)))))
    (values (second found) (third found))))

(defun note-handles (replay)
  (let ((run (replay-run replay)))
    (loop for (n birth path) in (yard-nodes (hl:ui-snapshot run))
          do (setf (gethash birth (drops-handles replay)) (ui:ui-handle run path)
                   (nth (1- n) (drops-last-births replay)) birth))))

(defun last-handle (replay n)
  "The handle of the last node there was at the place N."
  (gethash (nth (1- n) (drops-last-births replay)) (drops-handles replay)))

;;; ---- Who drops ----

(defgeneric driver-drag (driver view id card from)
  (:documentation "VIEW, attached under ID, drops the payload of CARD on the bin of its tree and names the
node FROM as the source, 0 for none: the one its tree has, else the last there was. Returns the result.")
  (:method ((driver drops-driver) view id card from)
    (let* ((replay (driver-replay driver))
           (handles (drops-handles replay))
           (birth (and (plusp from) (shown-node driver view from)))
           (event (list :id (next-event replay id) :commit (driver-view-commit driver view)
                        :handle (gethash (shown-node driver view 3) handles)
                        :event :drop :payload (list (drop-payload card) :on nil)
                        :source (cond ((zerop from) nil)
                                      (birth (gethash birth handles))
                                      (t (last-handle replay from))))))
      (cond ((eq :connected (hl:headless-view-link view))
             (first (ui:ui-deliver (replay-run replay) id (list event))))
            (t (push event (getf (drops-waiting replay) id))
               (list :id (getf event :id) :status :queued))))))

(defmethod driver-return ((driver drops-driver) view)
  (let* ((replay (driver-replay driver))
         (id (hl:headless-view-id view))
         (waiting (reverse (getf (drops-waiting replay) id))))
    (call-next-method)
    (setf (getf (drops-waiting replay) id) '())
    (when waiting
      (ui:ui-deliver (replay-run replay) id
                     (loop for event in waiting collect (append event '(:queued t)))))))

(defun drop-by-agent (run card)
  "An agent drops CARD on the bin. Returns a result plist."
  (let* ((nodes (yard-nodes (hl:ui-snapshot run)))
         (source (or (third (assoc card nodes)) (list "main" "no such card"))))
    (handler-case (progn (ui:ui-act (third (assoc 3 nodes)) :drop :value (list source :on) :run run)
                         (list :status :applied))
      (ui:ui-not-actionable (c) (list :status :refused :reason (ui:ui-error-reason c))))))

(defun drop-by-display (replay card source)
  "The run's display drops the payload of CARD and names SOURCE. Returns a result plist."
  (let* ((run (replay-run replay))
         (bin (third (assoc 3 (yard-nodes (hl:ui-snapshot run)))))
         (ui:*ui-drop-source* source))
    (list :status (if (ui:ui-dispatch run (ui:ui-handle run bin) :drop (drop-payload card) :on nil)
                      :applied
                      :ignored))))

(defun perform-on-yard (driver replay action picks)
  "Do ACTION of UI-DROPS-MODEL. Returns the results it was answered, in order."
  (let* ((run (replay-run replay)) (v (pick picks :v)) (n (pick picks :n)) (m (pick picks :m))
         (program (drops-program replay)))
    (flet ((is (name) (string= action name))
           (by (who) (setf (yard-sender program) who))
           (none (&rest values) (declare (ignore values)) '())
           (say (&rest message) (ui:ui-send message run) '()))
      (cond ((is "dropOnBin") (list (driver-drag driver (first-view replay v) v n m)))
            ((is "leave") (none (driver-drop driver (first-view replay v))))
            ((is "comeBack") (driver-return driver (first-view replay v)))
            ((is "agentDrop") (by 3) (list (drop-by-agent run n)))
            ((is "displayDrop")
             (by 0)
             (list (drop-by-display replay n (and (plusp m) (last-handle replay m)))))
            ((is "outsideDrop") (by 0) (list (drop-by-display replay 0 :outside)))
            ((is "remount") (say :remount n))
            ((is "toggleCard") (say :toggle n))
            ((is "switchCard") (say :switch n))
            ((is "moveBin") (say :move))
            (t (error 'sp:spec-error
                      :message (format nil "drops driver: unmapped action ~a" action)))))))

(defun drop-status (result)
  "The model's name for RESULT. A reason it has no name for stays itself."
  (if (eq :refused (getf result :status))
      (case (getf result :reason)
        (:gone :refused-gone) (:denied :refused-denied) (:stale :refused-stale)
        (:drop :refused-itself) (:locked :refused-locked) (:drop-source :refused-no-source)
        (:not-draggable :refused-not-draggable)
        (t (getf result :reason)))
      (getf result :status)))

(defmethod mbt:mbt-apply ((driver drops-driver) (replay drops-replay) action picks state)
  (declare (ignore state))
  (setf (replay-last-results replay)
        (mapcar #'drop-status (perform-on-yard driver replay action picks)))
  (driver-settle driver (replay-run replay))
  (note-handles replay)
  replay)

(defmethod mbt:mbt-observe ((driver drops-driver) (replay drops-replay))
  (let* ((run (replay-run replay)) (tree (hl:ui-snapshot run)) (yard (ui:ui-model run)))
    (flet ((per-view (function)
             (sp:map-by (drops-const 'drops:views)
                        (lambda (id) (funcall function id (first-view replay id))))))
      (list (cons "commit" (ui:ui-run-commit run))
            (cons "at" (births-shown tree))
            (cons "link" (per-view (lambda (id view) (declare (ignore view)) (ui:ui-view-link run id))))
            (cons "viewCommit" (per-view (lambda (id view) (declare (ignore id))
                                           (driver-view-commit driver view))))
            (cons "shows" (per-view (lambda (id view) (declare (ignore id))
                                      (births-shown (driver-view-tree driver view)))))
            (cons "taken" (apply #'sp:make-seq
                                 (loop for (who . card) in (reverse (yard-taken yard))
                                       collect (sp:rec :by who :card card))))
            (cons "lastResults" (apply #'sp:make-seq (replay-last-results replay)))))))
