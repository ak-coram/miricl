(defpackage #:soundness-constructor-callback (:use #:cl))
(in-package #:soundness-constructor-callback)

(defclass record () ((payload :initarg :payload) (written-slot)))
(defvar *compute* nil)
(defclass computed-record (record) ((computed :type integer :initform (funcall *compute*))))

(defun install-writer ()
  (eval '(defmethod (setf miricl-mop:slot-value-using-class) :after
           ((value (eql 99)) class (object record) slot)
           (declare (ignore value class))
           (setf (slot-value object 'written-slot) (miricl-mop:slot-definition-name slot)))))

(defun check-writer ()
  (let ((class (find-class 'record)) (method nil))
    (dotimes (i 12) (make-instance class :payload i))
    (unwind-protect
         (progn
           (setf method (install-writer))
           ;; The writer must also apply when none of the intervening
           ;; constructions used its EQL-specialized value.
           (dotimes (i 12) (make-instance class :payload i))
           (let ((object (make-instance class :payload 99)))
             (and (= (slot-value object 'payload) 99)
                  (eq (slot-value object 'written-slot) 'payload))))
      (when method (remove-method #'(setf miricl-mop:slot-value-using-class) method)))))

(defun check-initfunction ()
  (let ((class (find-class 'computed-record)) (method nil) (calls 0))
    (let ((*compute* (lambda () 1)))
      (dotimes (i 12) (make-instance class :payload i)))
    (unwind-protect
         (let ((*compute* (lambda () (incf calls) (setf method (install-writer)) 99)))
           (let ((object (make-instance class :payload 7)))
             (and (= calls 1) (= (slot-value object 'payload) 7)
                  (= (slot-value object 'computed) 99)
                  (eq (slot-value object 'written-slot) 'computed))))
      (when method (remove-method #'(setf miricl-mop:slot-value-using-class) method)))))
