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

(defclass default-parent ()
  ((payload :initarg :payload) (serial :initarg :serial))
  (:default-initargs :serial (funcall *compute*)))
(defclass default-child (default-parent) ())

(defun check-default-redefinition ()
  (let ((calls 0) (class (find-class 'default-child)))
    (let ((*compute* (lambda () :warm)))
      (dotimes (i 3) (make-instance class :payload i)))
    (let* ((*compute*
             (lambda ()
               (incf calls)
               (eval '(defclass default-parent ()
                        ((added :initform 81) (serial :initarg :serial) (payload :initarg :payload))
                        (:default-initargs :serial :next)))
               :current))
           (current (make-instance class :payload 17))
           (next (make-instance class :payload 19)))
      (and (= calls 1)
           (= (slot-value current 'added) 81) (= (slot-value current 'payload) 17)
           (eq (slot-value current 'serial) :current)
           (= (slot-value next 'payload) 19) (eq (slot-value next 'serial) :next)))))

(defclass shared-arguments () ((payload :initarg :original :initarg :alias)))
(defvar *replace-arguments* nil)
(defmethod shared-initialize :around ((object shared-arguments) slots &rest args)
  (declare (ignore args))
  (if *replace-arguments*
      (call-next-method object slots :alias :changed :original :ignored)
      (call-next-method)))

(defun check-shared-arguments ()
  (let ((class (find-class 'shared-arguments)))
    (dotimes (i 3)
      (make-instance class :alias i :original nil)
      (make-instance class :original i))
    (let ((*replace-arguments* t))
      (eq (slot-value (make-instance class :original :caller) 'payload) :changed))))

(defclass constant-slot () ((payload :initform 37)))

(defun constant-slot-function ()
  (miricl-mop:slot-definition-initfunction
   (find 'payload (miricl-mop:class-slots (find-class 'constant-slot))
         :key #'miricl-mop:slot-definition-name)))

(defun warm-constant-slot ()
  (dotimes (i 3) (make-instance 'constant-slot))
  (= (slot-value (make-instance 'constant-slot) 'payload) 37))

(defun rejects-private-constant (shared)
  (let ((object (when shared (allocate-instance (find-class 'constant-slot)))))
    (handler-case
        (progn (if shared (shared-initialize object t) (make-instance 'constant-slot)) nil)
      (error () (or (null object) (not (slot-boundp object 'payload)))))))
