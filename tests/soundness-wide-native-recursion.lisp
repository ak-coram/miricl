(in-package :cl-user)

(defmacro define-wide-native-recursion (name callee arity demand policy)
  ;; Separately installed native functions keep every operand live across
  ;; the recursive call. Collection also keeps the full value-list path live.
  (let* ((arguments (loop repeat (1- arity) collect (gensym "ARG")))
         (call `(,callee (1- depth) ,@arguments))
         (result `(values err (+ sum ,@arguments) state)))
    `(setf (fdefinition ',name)
           (miricl-compiler:compile-native
             '(lambda (depth ,@arguments)
                (declare (optimize ,@policy))
                (if (zerop depth)
                    (values nil (+ ,@arguments) :state)
                    ,(ecase demand
                       (:captured `(multiple-value-bind (err sum state) ,call ,result))
                       (:full `(let ((items (multiple-value-list ,call)))
                                 (values (first items) (+ (second items) ,@arguments)
                                         (third items)))))))
             :name ',name))))

(defmacro define-wide-native-pair (left right arity demand &rest policy)
  (let ((policy (or policy '((safety 1) (speed 1) (space 2) (debug 1)))))
    `(progn (define-wide-native-recursion ,left ,right ,arity ,demand ,policy)
            (define-wide-native-recursion ,right ,left ,arity ,demand ,policy))))

(define-wide-native-pair soundness-wide-left soundness-wide-right 11 :captured
  (safety 0) (speed 3) (space 1) (debug 0))
(define-wide-native-pair soundness-five-left soundness-five-right 5 :full)
(define-wide-native-pair soundness-eight-left soundness-eight-right 8 :full)
(define-wide-native-pair soundness-eight-captured-left soundness-eight-captured-right 8 :captured)

(defun check-wide-native-recursion ()
  (loop with depth = 1200
        for (function arity) in '((soundness-wide-left 11) (soundness-five-left 5)
                                  (soundness-eight-left 8) (soundness-eight-captured-left 8))
        for args = (loop for i from 1 below arity collect i)
        always (equal (multiple-value-list (apply function depth args))
                      (list nil (* (1+ depth) (reduce #'+ args)) :state))))
