;;;; Compiled with the optional free declaration service installed.
(in-package :miricl-compiler)

(defun soundness-documented (name &optional env)
  "Documentation precedes the declarations."
  (declare (ignore name env) (soundness-free :local))
  (soundness-free-value))

(defun soundness-documented-local (value)
  (flet ((read-value (x)
           (declare (ignorable x))
           "Documentation between declarations."
           (declare (soundness-free :inner))
           (values (soundness-free-value) x)))
    (multiple-value-list (read-value value))))

(defun soundness-string-result ()
  (declare (soundness-free :unused))
  "Result")
