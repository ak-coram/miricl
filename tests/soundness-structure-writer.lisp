(in-package #:cl-user)

(defvar *structure-write-hook* nil)
(defun soundness-slot-integer-p (value)
  (when *structure-write-hook* (funcall *structure-write-hook*))
  (integerp value))

(defstruct (soundness-write (:constructor make-soundness-write (other &aux checked)))
  other (checked 0 :type (satisfies soundness-slot-integer-p)))

(let ((object (make-soundness-write :same)) (control (make-soundness-write :same))
      (observed nil))
  (assert (not (slot-boundp object 'checked)))
  (assert (handler-case (progn (setf (soundness-write-checked object) :invalid) nil)
            (type-error () (not (slot-boundp object 'checked)))))
  (setf (soundness-write-checked control) 67)
  ;; The predicate materializes the previously absent slot before the
  ;; generated writer commits. The completed objects have equal slot values.
  (let ((*structure-write-hook*
          (lambda ()
            (let ((*structure-write-hook* nil))
              (setf (soundness-write-checked object) 12)
              (setq observed (soundness-write-checked object))))))
    (setf (soundness-write-checked object) 67))
  (assert (eql observed 12))
  (assert (eql (soundness-write-checked object) 67))
  (assert (equalp object control)))
