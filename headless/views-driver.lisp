(in-package #:ui-spec.headless)

;;; Replays UI-VIEWS-MODEL traces against ui-protocol: a headless run of a
;;; program with a :COMPACT tree of its own, and scripted views in the three
;;; shapes of the model. Everything is read back from ui-protocol: the frames,
;;; the results, the views' own trees and outboxes, the run's mirrors.
;;;
;;; A value N of the model is the text of N in the fields.

(defun views-const (name)
  "The value of the constant NAME in the instance of UI-VIEWS-MODEL the traces come from."
  (cdr (assoc name (mbt:instance-consts 'views:ui-views-model))))

;;; ---- The program ----

(defstruct (board (:constructor make-board ()))
  "The model of the program: two titles nobody checks, the panel, the field's place
and the value of both fields."
  (title 0 :type integer)
  (label 0 :type integer)
  (panel t :type boolean)
  (place :in-panel :type (member :in-panel :in-window))
  (text "0" :type string))

(defclass board-program () ()
  (:documentation "The program the views driver runs: its model is a BOARD."))

(defmethod ui:ui-init ((program board-program))
  (values (make-board) nil))

(defun board-field (model key)
  (ui:text-input "field" :key key :value (board-text model) :on-change :typed))

(defmethod ui:ui-view ((program board-program) model)
  (let ((field (list (board-field model (ui:run-key "field"))))
        (place (board-place model)))
    (ui:window (append (when (board-panel model)
                         (list (ui:stack (when (eq place :in-panel) field) :key "panel")))
                       (when (eq place :in-window) field))
               :key "main" :title (format nil "Title ~d" (board-title model)))))

(defmethod ui:ui-view-classes ((program board-program))
  '(:compact))

(defmethod ui:ui-view-as ((program board-program) model (class (eql :compact)))
  (ui:window (list (ui:text (format nil "Label ~d" (board-label model)) :key "label")
                   (board-field model "field"))
             :key "mini"))

(defmethod ui:ui-update ((program board-program) model message)
  (if (eq message :quit)
      (values model :quit)
      (let ((next (copy-board model)))
        (cond ((eq message :title) (incf (board-title next)))
              ((eq message :label) (incf (board-label next)))
              ((eq message :panel) (setf (board-panel next) (not (board-panel next))))
              ((eq message :move)
               (setf (board-place next) (if (eq (board-place next) :in-panel) :in-window :in-panel)))
              ((and (consp message) (member (first message) '(:typed :value)))
               (setf (board-text next) (second message)))
              (t (error 'sp:spec-error
                        :message (format nil "views driver: its program got the message ~s" message))))
        (values next nil))))

(defun board-access ()
  "Who may do what: everyone reads, a writer changes."
  (policy:make-policy
   :name "ui-spec-views"
   :rules '((permit :id "everyone-reads" :action "read")
            (permit :id "writers-change" :action "change" :when (principal "writer")))))

;;; ---- The driver ----

(defclass views-replay (replay) ()
  (:documentation "One replay of a UI-VIEWS-MODEL trace. LAST-FRAME is the frame map."))

(defclass views-driver (headless-driver)
  ((audience-rules :initarg :audience-rules :reader driver-audience-rules
                   :documentation "The run's :AUDIENCE-RULES.")
   (view-access :initarg :view-access :reader driver-view-access
                :documentation "The run's :VIEW-ACCESS."))
  (:documentation "A SPEC-PROTOCOL.MBT:MBT-DRIVER that replays UI-VIEWS-MODEL traces against a
headless ui-protocol run and its scripted views."))

(defun make-views-driver (&key (commit-history (views-const 'views:history))
                            (audience-rules (ui:ui-audience-rules :echo :per-view))
                            (view-access (board-access)))
  "A VIEWS-DRIVER. The defaults are what the model is a model of; another
AUDIENCE-RULES or VIEW-ACCESS is a fault that the traces must catch."
  (check-type commit-history (integer 0))
  (make-instance 'views-driver :commit-history commit-history :away-timeout 60
                               :audience-rules audience-rules :view-access view-access))

(defmethod mbt:mbt-init ((driver views-driver) state)
  (declare (ignore state))
  (driver-stop driver)
  (let ((replay (make-instance 'views-replay
                               :run (hl:make-headless-ui
                                     (make-instance 'board-program)
                                     :commit-history (driver-commit-history driver)
                                     :away-timeout (driver-away-timeout driver)
                                     :audience-rules (driver-audience-rules driver)
                                     :view-access (driver-view-access driver)))))
    (setf (replay-last-frame replay) (new-frames replay '())
          (driver-replay driver) replay)))

;;; ---- What a view shows ----

(defun view-in-replay (replay id)
  (cdr (assoc id (replay-views replay))))

(defun field-in (nodes &optional path)
  "The field in the snapshot NODES, and its key path; NIL without one."
  (loop for (class key props children) in nodes
        for here = (append path (list key))
        do (if (eq class 'ui:text-input)
               (return (values props here))
               (multiple-value-bind (found where) (field-in children here)
                 (when where (return (values found where)))))))

(defun field-text (nodes)
  "The value of the field in NODES as the model's integer, or NIL without a field."
  (multiple-value-bind (props path) (field-in nodes)
    (when path (parse-integer (cdr (assoc :value props))))))

(defun without-values (nodes)
  "The snapshot NODES without the value of the field: a refused report leaves its own there."
  (loop for (class key props children) in nodes
        collect (list class key
                      (if (eq class 'ui:text-input) (remove :value props :key #'car) props)
                      (without-values children))))

(defun shown-by-run (run view)
  "What the run's own mirror has for VIEW, or :NOT-THERE when the view shows another mirror."
  (let ((tree (hl:ui-snapshot run))
        (root (hl:headless-view-root view)))
    (cond ((eq (hl:headless-view-class view) :compact) :not-there)
          (root (let ((nodes tree) (node nil))
                  (dolist (key root (and node (list node)))
                    (setf node (find key nodes :key #'second :test #'equal)
                          nodes (fourth node)))))
          (t tree))))

(defun check-view-trees (replay action state)
  "The own tree of every connected view is the run's; views of :COMPACT, whose mirror no
view-independent function shows, are compared with each other."
  (let ((run (replay-run replay)) (compact nil))
    (loop for (id . view) in (reverse (replay-views replay))
          when (eq :connected (hl:headless-view-link view))
            do (let* ((own (without-values (hl:headless-view-snapshot view)))
                      (there (shown-by-run run view))
                      (expected (cond ((listp there) (without-values there))
                                      (compact)
                                      (t (setf compact own)))))
                 (unless (equal expected own)
                   (restart-case
                       (error 'sp:spec-conformance-divergence
                              :step-index (itf:state-index state) :action action :variable "tree"
                              :expected (list :view id :tree expected)
                              :actual (list :view id :tree own))
                     (continue ()
                       :report "Ignore this view's tree and keep replaying."
                       nil)))))))

;;; ---- Actions ----

(defun attach-shaped (replay id shape)
  (let ((view (apply #'hl:make-headless-view (replay-run replay)
                     :id id
                     :principal (if (sp:set-in-p id (views-const 'views:readers)) "reader" "writer")
                     (ecase shape
                       (:whole '())
                       (:panel '(:root ("main" "panel")))
                       (:compact '(:class :compact))))))
    (push (cons id view) (replay-views replay))))

(defun type-in (replay id value)
  "A person types VALUE into the field of view ID. Returns the result."
  (let ((view (view-in-replay replay id)))
    (hl:headless-view-fire view (nth-value 1 (field-in (hl:headless-view-snapshot view)))
                           :change (princ-to-string value))))

(defun perform-on-views (replay action picks)
  "Do ACTION of UI-VIEWS-MODEL. Returns the results it was answered, in order."
  (let* ((run (replay-run replay)) (v (pick picks :v)) (view (view-in-replay replay v)))
    (flet ((is (name) (string= action name))
           (none (&rest values) (declare (ignore values)) '())
           (say (message) (ui:ui-send message run) '()))
      (cond ((is "attachView") (none (attach-shaped replay v (pick picks :how))))
            ((is "dropView") (none (hl:headless-view-drop view)))
            ((is "returnView") (hl:headless-view-return view))
            ((is "closeView") (none (hl:headless-view-close view)))
            ((is "report") (list (type-in replay v (pick picks :x))))
            ((is "race") (list (type-in replay v (pick picks :x))
                               (type-in replay (pick picks :u) (pick picks :y))))
            ((is "commitTitle") (say :title))
            ((is "commitMini") (say :label))
            ((is "togglePanel") (say :panel))
            ((is "moveField") (say :move))
            ((is "commitValue") (say (list :value (princ-to-string (pick picks :x)))))
            ((is "quit") (say :quit))
            (t (error 'sp:spec-error
                      :message (format nil "views driver: unmapped action ~a" action)))))))

;;; ---- What an action was answered ----

(defun told-values (ops)
  "The values the (:SET handle :VALUE x) ops of OPS give a field, in order."
  (loop for op in ops
        when (and (eq (first op) :set) (eq (third op) :value))
          collect (parse-integer (fourth op))))

(defun new-frames (replay marks)
  "View id -> the frames each view got since MARKS, in the model's terms."
  (views-map
   (lambda (id)
     (let ((view (view-in-replay replay id)))
       (apply #'sp:make-seq
              (when view
                (loop for (kind ops commit) in (nthcdr (or (cdr (assoc id marks)) 0)
                                                       (hl:headless-view-frames view))
                      collect (sp:rec :kind kind :at-commit commit :touched (and ops t)
                                      :told (apply #'sp:make-seq (told-values ops))))))))))

(defun views-map (function)
  "The map view id -> (FUNCTION id), total over the views of the instance."
  (sp:map-by (views-const 'views:views) function))

(defmethod mbt:mbt-apply ((driver views-driver) (replay views-replay) action picks state)
  (let ((marks (loop for (id . view) in (replay-views replay)
                     collect (cons id (length (hl:headless-view-frames view))))))
    (setf (replay-last-results replay)
          (mapcar #'views-status (perform-on-views replay action picks)))
    (hl:ui-step (replay-run replay))
    (setf (replay-last-frame replay) (new-frames replay marks)))
  (check-view-trees replay action state)
  replay)

(defun views-status (result)
  "RESULT-STATUS, with the reason that only UI-VIEWS-MODEL has."
  (if (eq :denied (getf result :reason)) :refused-denied (result-status result)))

(defmethod mbt:mbt-observe ((driver views-driver) (replay views-replay))
  (let ((run (replay-run replay)))
    (flet ((per-view (function default)
             (views-map (lambda (id)
                          (let ((view (view-in-replay replay id)))
                            (if view (funcall function view) default))))))
      (list (cons "commit" (ui:ui-run-commit run))
            (cons "ended" (and (hl:ui-quit-p run) t))
            (cons "value" (parse-integer (board-text (ui:ui-model run))))
            (cons "mirrors" (reduce #'sp:set-union
                                    (mapcar (lambda (class)
                                              (sp:make-set (if (eq class :full) :whole class)))
                                            (ui:ui-run-mirrors run))
                                    :initial-value (sp:make-set)))
            (cons "link" (views-map (lambda (id) (ui:ui-view-link run id))))
            (cons "viewCommit" (per-view #'hl:headless-view-commit 0))
            (cons "sees" (per-view (lambda (view)
                                     (and (field-text (hl:headless-view-snapshot view)) t))
                                   nil))
            (cons "shown" (per-view (lambda (view)
                                      (or (field-text (hl:headless-view-snapshot view)) 0))
                                    0))
            (cons "outbox"
                  (per-view (lambda (view)
                              (apply #'sp:make-seq
                                     (loop for event in (hl:headless-view-outbox view)
                                           collect (sp:rec :made (getf event :commit)
                                                           :text (parse-integer
                                                                  (first (getf event :payload)))))))
                            (sp:make-seq)))
            (cons "frames" (replay-last-frame replay))
            (cons "lastResults" (apply #'sp:make-seq (replay-last-results replay)))))))
