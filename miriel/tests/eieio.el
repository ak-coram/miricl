;;; Class definitions and methods are compiled in each execution mode.  -*- lexical-binding: t; -*-

(require 'eieio)

(defvar miriel-demo-created 0)
(setq miriel-demo-created 0)

(defclass miriel-counter ()
  ((value :initarg :value :type integer :accessor miriel-counter-value
          :initform (setq miriel-demo-created (1+ miriel-demo-created)))
   (label :type (or null string) :reader miriel-label :writer miriel-label-set)
   (shared :allocation :class :initform 0)))

(defclass miriel-stepper (miriel-counter)
  ((step :initarg :step :initform 3 :type integer)))

(cl-defmethod initialize-instance :after ((counter miriel-counter) &optional _args)
  (miriel-label-set counter "ready"))

(cl-defgeneric miriel-demo-step (counter amount))

(cl-defmethod miriel-demo-step ((counter miriel-counter) amount)
  (setf (miriel-counter-value counter)
        (+ (miriel-counter-value counter) amount)))

(cl-defmethod miriel-demo-step ((counter miriel-stepper) (amount integer))
  (cl-call-next-method counter (* (oref counter step) amount)))

(cl-defmethod miriel-demo-step :around ((counter miriel-stepper) amount)
  (list (miriel-label counter) (cl-call-next-method)))

(let ((counter (miriel-counter))
      (stepper (make-instance 'miriel-stepper :value 4))
      (n 0))
  (list
   miriel-demo-created
   (miriel-demo-step counter 2)
   (miriel-demo-step stepper 4)
   (setf (oref stepper step) 5)
   (setf (slot-value (progn (setq n (1+ n)) counter) 'value) 17)
   n
   (setf (miriel-counter-value counter) 20)
   (progn (oset counter shared 8)
          (list (oref (miriel-counter) shared) (oref stepper shared)))
   (condition-case err (oset counter value "bad")
     (invalid-slot-type (car err)))
   (condition-case err (slot-value counter 'missing)
     (invalid-slot-name (car err)))
   (condition-case err (miriel-demo-step 'bad 2)
     (cl-no-applicable-method (car err)))
   (eq (eieio-object-class-name stepper) 'miriel-stepper)
   (memq 'value (mapcar #'eieio-slot-descriptor-name
                        (eieio-class-slots (find-class 'miriel-counter))))
   (miriel-counter-value counter)))
