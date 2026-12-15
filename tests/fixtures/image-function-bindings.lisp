(in-package #:cl-user)

(defun image-binding-target (value)
  (list :original value))

(eval '(defun image-binding-caller (value)
         (image-binding-target value)))

(defparameter *image-original-callable* (fdefinition 'image-binding-target))

(defun (setf image-binding-place) (new-value cell)
  (setf (car cell) new-value))

(defparameter *image-original-setter* (fdefinition '(setf image-binding-place)))

(let ((fresh (gensym))
      (cell (list :old)))
  (fmakunbound fresh)
  (assert (not (fboundp fresh)))
  (assert (equal (image-binding-caller 42) '(:original 42)))
  (assert (eq :updated (setf (image-binding-place cell) :updated)))
  (assert (equal cell '(:updated)))
  (fmakunbound 'image-binding-target)
  (fmakunbound '(setf image-binding-place))
  (assert (not (fboundp 'image-binding-target)))
  (assert (not (fboundp '(setf image-binding-place))))
  (assert (handler-case (progn (image-binding-caller 1) nil) (undefined-function () t)))
  (assert (handler-case (progn (fdefinition '(setf image-binding-place)) nil) (undefined-function () t))))

(defmacro image-binding-target (value)
  (list 'quote (list :macro value)))

(assert (and (fboundp 'image-binding-target) (macro-function 'image-binding-target)
             (progn (fdefinition 'image-binding-target) t)))
(setf (symbol-function 'image-binding-target) (lambda (value) (list :replacement value))
      (fdefinition '(setf image-binding-place))
      (lambda (value cell) (setf (car cell) (list value)) value))
(assert (not (macro-function 'image-binding-target)))
(fmakunbound 'image-absent-target)
(fmakunbound '(setf image-absent-target))

(defun check-image-function-bindings ()
  (let ((cell (list :start))
        (copy (copy-symbol 'image-binding-target t)))
    (and (eq (fdefinition copy) (symbol-function 'image-binding-target))
         (equal (image-binding-caller 42) '(:replacement 42))
         (equal (funcall *image-original-callable* 42) '(:original 42))
         (eq :old (funcall *image-original-setter* :old cell))
         (eq :new (setf (image-binding-place cell) :new))
         (equal cell '((:new)))
         (null (fboundp 'image-absent-target))
         (null (fboundp '(setf image-absent-target)))
         (not (macro-function 'image-binding-target))
         (eq (fdefinition 'car) (symbol-function 'car))
         (eq :test (funcall (fdefinition '(setf aref)) :test (make-array 1) 0)))))

(assert (check-image-function-bindings))

(defclass image-binding-box () ((payload :initarg :payload)))
(defvar *image-slot-observer* nil)

(defun check-image-construction (&optional observer)
  (dotimes (i 8 t)
    (let* ((*image-slot-observer* nil)
           (box (make-instance 'image-binding-box :payload i)))
      ;; Observe construction before SLOT-VALUE can call any reader itself.
      (assert (eq *image-slot-observer* observer))
      (assert (= i (slot-value box 'payload))))))

(defun install-image-slot-observer (observer)
  (check-image-construction)
  (ecase observer
    (:effective
     (defmethod miricl-mop:compute-effective-method :around
         ((gf (eql #'miricl-mop:class-slots)) combination methods)
       (declare (ignore combination methods))
       (list 'progn '(setq *image-slot-observer* :effective) (call-next-method))))
    (:discriminator
     (let ((original (miricl-mop:compute-discriminating-function #'miricl-mop:class-slots)))
       (miricl-mop:set-funcallable-instance-function
        #'miricl-mop:class-slots
        (lambda (class)
          (setq *image-slot-observer* :discriminator)
          (funcall original (list class)))))))
  (check-image-construction observer))

(values)
