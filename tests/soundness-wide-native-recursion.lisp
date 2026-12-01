(in-package :cl-user)

(defmacro define-wide-native-recursion (name callee)
  ;; Hold a continuation and three values across a call to a separately
  ;; installed native function. Keep all ten data arguments live.
  (let ((arguments (loop repeat 10 collect (gensym "ARG"))))
    `(setf (fdefinition ',name)
           (miricl-compiler:compile-native
             '(lambda (depth ,@arguments)
                (declare (optimize (safety 0) (speed 3) (space 1) (debug 0)))
                (if (zerop depth)
                    (values nil (+ ,@arguments) :state)
                    (multiple-value-bind (err result state)
                        (,callee (1- depth) ,@arguments)
                      (values err (+ result ,@arguments) state))))
             :name ',name))))

(define-wide-native-recursion soundness-wide-left soundness-wide-right)
(define-wide-native-recursion soundness-wide-right soundness-wide-left)

(defun check-wide-native-recursion ()
  (let ((depth 1200))
    (multiple-value-bind (err result state)
        (apply #'soundness-wide-left depth '(1 2 3 4 5 6 7 8 9 10))
      (and (null err) (= result (* 55 (1+ depth))) (eq state :state)))))
