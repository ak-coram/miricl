;;;; Live discriminator selection across class and effective-method callbacks.
(in-package :miricl-compiler)

(setq *compile-evaluations* nil)
(ensure-compiler)

(defgeneric soundness-discriminator-current (object))
(defmethod soundness-discriminator-current ((object condition))
  (declare (ignore object))
  (values :old :default))
(defvar *soundness-discriminator-current-armed* nil)
(defvar *soundness-discriminator-current-calls* 0)
(defvar *soundness-discriminator-current-name* nil)

(assert
 (let* ((driver (compile-native '(lambda (object)
                  (declare (optimize (space 3) (speed 1) (safety 1) (debug 1)))
                  (multiple-value-list (soundness-discriminator-current object)))))
        (ordinary (make-condition 'simple-condition))
        (named (symbol-function (compiler-primitive 10 1 "%%NAMED-CLASS")))
        (hook nil))
   (unwind-protect
        (progn
          (setq hook
                (eval '(defmethod miricl-mop:finalize-inheritance :after
                           ((class standard-class))
                         (when (and *soundness-discriminator-current-armed*
                                    (eq (class-name class) *soundness-discriminator-current-name*))
                           (setq *soundness-discriminator-current-armed* nil)
                           (incf *soundness-discriminator-current-calls*)
                           (miricl-mop:set-funcallable-instance-function
                            #'soundness-discriminator-current
                            (lambda (object)
                              (declare (ignore object))
                              (values :new nil :discriminator)))))))
          (dotimes (i 3)
            (assert (equal (funcall driver ordinary) '(:old :default))))
          ;; Unlike FIND-CLASS, this lookup preserves the lazy precondition.
          (setq *soundness-discriminator-current-name*
                (find-if (lambda (name) (null (funcall named name)))
                         '(floating-point-inexact floating-point-underflow floating-point-overflow
                           floating-point-invalid-operation storage-condition print-not-readable)))
          (unless *soundness-discriminator-current-name*
            (error "Dispatch callback fixture needs an unmaterialized builtin condition class"))
          (let ((lazy (make-condition *soundness-discriminator-current-name*)))
            (when (funcall named *soundness-discriminator-current-name*)
              (error "Dispatch callback fixture materialized its class before dispatch"))
            (setq *soundness-discriminator-current-armed* t
                  *soundness-discriminator-current-calls* 0)
            ;; Observe the in-flight call before any class-inspecting helper.
            (let ((result (funcall driver lazy)))
              (and (equal result '(:new nil :discriminator))
                   (not *soundness-discriminator-current-armed*)
                   (plusp *soundness-discriminator-current-calls*)
                   (equal (funcall driver ordinary) '(:new nil :discriminator))))))
     (setq *soundness-discriminator-current-armed* nil)
     (when hook (remove-method #'miricl-mop:finalize-inheritance hook)))))

(defgeneric soundness-discriminator-effective (object))
(defmethod soundness-discriminator-effective ((object integer))
  (declare (ignore object))
  (values :old :integer))
(defmethod soundness-discriminator-effective ((object symbol))
  (declare (ignore object))
  (values :old :symbol))
(defvar *soundness-discriminator-effective-calls* 0)

(let ((hook nil) (*soundness-discriminator-effective-calls* 0))
  (unwind-protect
       (progn
         (setq hook
               (eval '(defmethod miricl-mop:compute-effective-method :around
                          ((generic (eql #'soundness-discriminator-effective)) combination methods)
                        (declare (ignore combination methods))
                        (incf *soundness-discriminator-effective-calls*)
                        (miricl-mop:set-funcallable-instance-function
                         generic (lambda (object) (values :new object)))
                        (call-next-method))))
         (assert (equal (multiple-value-list (soundness-discriminator-effective 42)) '(:new 42)))
         (assert (= *soundness-discriminator-effective-calls* 1))
         (assert (equal (multiple-value-list (soundness-discriminator-effective :later)) '(:new :later))))
    (when hook (remove-method #'miricl-mop:compute-effective-method hook))))

(let* ((keyword (list :named 'argument))
       (form (list 'quote (list :shared)))
       (lambda-list (list '&key (list keyword form)))
       (generic (ensure-generic-function 'soundness-dispatch-snapshot :lambda-list lambda-list))
       (read (miricl-mop:generic-function-lambda-list generic)))
  (assert (equal read lambda-list))
  (assert (eq (second (second read)) form))
  (setf (car keyword) :outside
        (car (first (second read))) :reader)
  (assert (eq (first (first (second (miricl-mop:generic-function-lambda-list generic)))) :named))
  (let ((cyclic (list :named 'argument)))
    (setf (cddr cyclic) cyclic)
    (assert (handler-case
                (progn
                  (ensure-generic-function 'soundness-dispatch-snapshot
                    :lambda-list (list '&key (list cyclic)))
                  nil)
              (simple-type-error (error)
                (and (eq (type-error-datum error) cyclic)
                     (eq (type-error-expected-type error) 'list)))))
    (assert (eq (first (first (second (miricl-mop:generic-function-lambda-list generic)))) :named))))
(defclass soundness-superclass-reader () ())
(defvar *soundness-superclass-result* nil)
(defmethod miricl-mop:class-direct-superclasses :around
    ((class (eql (find-class 'soundness-superclass-reader))))
  (or *soundness-superclass-result* (call-next-method)))

(let* ((class (find-class 'soundness-superclass-reader))
       (parent (find-class 'standard-object))
       (cyclic (list parent)))
  (rplacd cyclic cyclic)
  (dolist (operation (list #'miricl-mop:compute-class-precedence-list
                           #'miricl-mop:finalize-inheritance))
    (dolist (malformed (list cyclic (cons parent 42) (list 42)))
      (let ((*soundness-superclass-result* malformed))
        (assert (handler-case (progn (funcall operation class) nil)
                  (type-error () t)))))
    (funcall operation class)
    (assert (member parent (miricl-mop:class-precedence-list class)))))
(values)
