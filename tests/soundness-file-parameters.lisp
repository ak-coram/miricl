;;;; Whole-program reachability through file-prepared ordinary lambda lists.
(let ((condition-operator (compiler-primitive 10 1 "%%CONDITION-FORM")))
  ;; Revisiting the same initializer after binding another parameter creates
  ;; a new lexical scope. Reject the cycle, then scan the repaired graph.
  (let* ((spec (list 'y nil))
         (function (list 'lambda (list 'x '&optional spec) 'y)))
    (setf (second spec) function)
    (assert (handler-case (progn (form-references function) nil)
              (compiler-input-error (condition)
                (eq function (compiler-error-datum condition)))))
    (setf (second spec) '(soundness-initializer-target))
    (assert (member (list :function (symbol-key 'soundness-initializer-target))
              (form-references function) :test #'equal)))
  (flet ((indirect (form)
           (member (list :indirect-call (symbol-name 'funcall))
             (nth-value 1 (form-references
               (list 'let '((fn (lambda (x) x))) form))) :test #'equal)))
    ;; An external keyword name is syntax even if it names a binding operator.
    ;; The current parameter is in scope only after its initializer.
    (assert (null (indirect '(lambda (&key ((multiple-value-bind arg) (funcall fn 4)))
                              (funcall fn arg)))))
    (assert (indirect '(lambda (&key ((multiple-value-bind fn) nil))
                         (funcall fn 4))))
    (assert (indirect '(lambda (&optional (arg nil fn) (next (funcall fn arg))) next)))
    (assert (indirect '(progn (lambda (&optional (x (setq fn (soundness-new-function)))) x)
                         (funcall fn 4))))
    (dolist (clause '((handler-case :no-error) (restart-case resume)) t)
      (assert (indirect (list condition-operator (first clause) '(values)
                         (list (second clause) '(&optional fn) '(funcall fn 4))))))))
