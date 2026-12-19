(in-package :cl-user)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defclass soundness-link () ((next :initarg :next) (other :initarg :other) (unused)))
  (defmethod make-load-form ((object soundness-link) &optional environment)
    (make-load-form-saving-slots object :environment environment)))

;; The last link is shared by every other link and closes a long cycle.
(defparameter *soundness-links*
  '#.(let* ((end (make-instance 'soundness-link :other nil)) (head end))
       (dotimes (i 1024)
         (setq head (make-instance 'soundness-link :next head :other end)))
       (setf (slot-value end 'next) head)
       head))

(let* ((head *soundness-links*) (end (slot-value head 'other)) (node head))
  (dotimes (i 1024)
    (assert (and (eq (slot-value node 'other) end)
                 (not (slot-boundp node 'unused))))
    (setq node (slot-value node 'next)))
  (assert (and (eq node end) (eq (slot-value node 'next) head))))
