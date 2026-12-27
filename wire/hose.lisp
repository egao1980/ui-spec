(in-package #:ui-spec.wire)

;;; A channel in one image whose messages a driver can hold back and lose.

(defclass hose (wire:wire-channel)
  ((peer :accessor hose-peer)
   (inbox :initform '() :accessor hose-inbox
          :documentation "The texts sent to this end and not read, oldest first.")
   (open :initform t :accessor hose-open-p)
   (held :initform nil :accessor hose-held-p
         :documentation "True: the texts wait, and a read finds nothing."))
  (:documentation "One end of a channel made by MAKE-HOSE. One thread."))

(defun make-hose ()
  "The two ends of a new channel, as two values."
  (let ((a (make-instance 'hose)) (b (make-instance 'hose)))
    (setf (hose-peer a) b (hose-peer b) a)
    (values a b)))

(defmethod wire:channel-send ((hose hose) text)
  (unless (hose-open-p hose)
    (error 'wire:wire-channel-closed :channel hose))
  (let ((peer (hose-peer hose)))
    (setf (hose-inbox peer) (append (hose-inbox peer) (list text)))))

(defmethod wire:channel-receive ((hose hose) &key timeout)
  (declare (ignore timeout))
  (cond ((hose-held-p hose) nil)
        ((hose-inbox hose) (pop (hose-inbox hose)))
        ((hose-open-p hose) nil)
        (t :eof)))

(defmethod wire:channel-close ((hose hose))
  (setf (hose-open-p hose) nil
        (hose-open-p (hose-peer hose)) nil))

(defmethod wire:channel-open-p ((hose hose))
  (hose-open-p hose))

(defun cut-hose (hose)
  "The channel breaks: what is in flight is lost, and both ends can read that it is over."
  (dolist (end (list hose (hose-peer hose)))
    (setf (hose-inbox end) '() (hose-held-p end) nil))
  (wire:channel-close hose))
