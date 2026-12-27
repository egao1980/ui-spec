(in-package #:ui-spec.wire)

;;; UI-SPEC.DROPS:UI-DROPS-MODEL traces with ui-wire between the run and its views.
;;; The display and the agent are in the run's image; the views' drops go through
;;; WIRE-VIEW-DROP, wait in the outbox of the view and are sent when it is back.

(defclass wire-drops-driver (wire-driver driver:drops-driver) ()
  (:documentation "A DROPS-DRIVER whose views are WIRE-VIEWs behind a channel."))

(defun make-wire-drops-driver (&rest keys &key (commit-history (driver:driver-drops-history))
                                            view-access drop-rules)
  "A WIRE-DROPS-DRIVER. The keys are those of MAKE-DROPS-DRIVER."
  (declare (ignore view-access drop-rules))
  (apply #'make-instance 'wire-drops-driver
         (append keys (list :commit-history commit-history :away-timeout 60))))

(defmethod driver:driver-view-options ((driver wire-drops-driver) id)
  ;; wire 1.2 is the first that says the source of a drop
  (list* :minor 2 (call-next-method)))

(defmethod driver:driver-drag ((driver wire-drops-driver) client id card from)
  (flet ((path (n) (nth-value 1 (driver:shown-node driver client n))))
    (let* ((view (client-view client)) (payload (driver:drop-payload card))
           (answer (cond ((zerop from) (wire:wire-view-fire view (path 3) :drop payload :on nil))
                         ((path from) (wire:wire-view-drop view (path from) (path 3) payload))
                         (t (error 'not-on-the-wire
                                   :message (format nil "the view ~s does not show node ~d, so it cannot name it"
                                                    id from))))))
      (cond ((eq :sent (getf answer :status))
             (exchange client)
             (result-of client (getf answer :id)))
            (t answer)))))
