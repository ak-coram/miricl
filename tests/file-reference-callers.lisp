(in-package :cl-user)

(defparameter *file-reference-order* (list (fboundp 'file-reference-projected)))
(defmacro file-reference-element (pair) (list 'car pair))
(defun file-reference-projected (pair) (file-reference-element pair))
(defun file-reference-primary (pair expected) (eq (file-reference-projected pair) expected))
(defmacro file-reference-element (pair) (list 'cdr pair))
(push (fboundp 'file-reference-projected) *file-reference-order*)

(defun file-reference-local (pair) (car pair))
(defun file-reference-out-of-line (pair expected)
  (declare (notinline file-reference-local))
  (eq (file-reference-local pair) expected))
(defun file-reference-dynamic (pair) (funcall (fdefinition 'file-reference-local) pair))
(defun file-reference-proclaimed (pair) (car pair))
(declaim (notinline file-reference-proclaimed))
(defun file-reference-after-proclamation (pair expected) (eq (file-reference-proclaimed pair) expected))
(defun file-reference-cross-file (pair expected) (eq (file-reference-external pair) expected))
(defun file-reference-shadow (pair)
  (flet ((file-reference-projected (x) (cdr x))) (file-reference-projected pair)))

(defun check-file-reference-bindings ()
  (let* ((a (list :a)) (b (list :b)) (pair (cons a b))
         (local (fdefinition 'file-reference-local)) (external (fdefinition 'file-reference-external))
         (proclaimed (fdefinition 'file-reference-proclaimed))
         (replacement (lambda (x) (values (cdr x) :second))))
    (and (equal *file-reference-order* '(t nil))
         (equal (multiple-value-list (file-reference-primary pair a)) '(t))
         (equal (multiple-value-list (file-reference-primary pair b)) '(nil))
         (eq (file-reference-shadow pair) b)
         (unwind-protect
              (progn
                (setf (fdefinition 'file-reference-local) replacement
                      (fdefinition 'file-reference-proclaimed) replacement
                      (fdefinition 'file-reference-external) replacement)
                (and (equal (multiple-value-list (file-reference-out-of-line pair b)) '(t))
                     (equal (multiple-value-list (file-reference-after-proclamation pair b)) '(t))
                     (equal (multiple-value-list (file-reference-cross-file pair b)) '(t))
                     (equal (multiple-value-list (file-reference-dynamic pair)) (list b :second))))
           (setf (fdefinition 'file-reference-local) local
                 (fdefinition 'file-reference-proclaimed) proclaimed
                 (fdefinition 'file-reference-external) external)))))
