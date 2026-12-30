;;;; Reinspect the installed bodies and invoke the saved aliases and closures.
(in-package #:miriel)
(dolist (name '("deferred-test-frozen" "deferred-test-live" "deferred-test-caller" "deferred-test-pair" "deferred-test-dynamic"))
  (let ((body (el-compiled-body (el-function (el-intern name)))))
    (assert (and body (miricl-compiler::compiler-primitive 26 body)
                 (not (miricl-compiler::compiler-primitive 44 body))))))
(assert (equal '((1 9 nil nil) (2 "two" 7 (8 9)) (3 t nil nil) (3 (8) nil nil)
                 (4 nil) 12 19 6 t)
               (eval-source
                "(list (deferred-test-frozen 9) (funcall deferred-test-saved \"two\" 7 8 9) (deferred-test-live t)
                       (deferred-test-caller '(8)) (funcall deferred-test-anon nil) (funcall (nth 2 deferred-test-cells))
                       (deferred-test-dynamic 8) (deferred-test-hir 5)
                       (condition-case err (deferred-test-frozen)
                         (wrong-number-of-arguments t)))")))
;; Direct special-form objects survive in function cells as well as in
;; the registry. A restored macro can still return one as its operator.
(assert (eval-source
         "(and (eq (indirect-function 'deferred-test-op-alias) (symbol-function 'if))
               (equal (func-arity 'deferred-test-op-alias) '(2 . unevalled))
               (equal (func-arity deferred-test-saved) '(1 . many))
               (equal (func-arity (nth 1 deferred-test-cells)) '(1 . 1))
               (equal (func-arity 'deferred-test-hir) '(1 . 1))
               (equal (deferred-test-choice t) '(41 43))
               (= (deferred-test-choose nil (error \"Unexpected branch\") 42) 42))"))
(in-package #:cl-user)
(values)
