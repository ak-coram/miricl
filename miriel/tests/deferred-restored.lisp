;;;; Reinspect the installed bodies and invoke the saved aliases and closures.
(in-package #:miriel)
(dolist (name '("deferred-test-frozen" "deferred-test-live" "deferred-test-caller"
                "deferred-test-pair" "deferred-test-dynamic" "deferred-test-read-arg"
                "deferred-test-dynamic-command" "deferred-test-lexical-command"))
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
;; A restored closure in a defcustom-style expression is already executable.
;; Read the live lexical or dynamic value without compiling a wrapper.
(let* ((*el-allow-compilation* nil)
       (var (el-intern "deferred-test-arg"))
       (reader (third (el-value (el-intern "deferred-test-cells"))))
       (form (list (el-intern "funcall") (list (el-intern "function") reader))))
  (progv (list var) '(18)
    (assert (= 18 (eval-form var)))
    (assert (= 42 (eval-form var (list (cons var 42) (cons var 17)))))
    (dolist (lexical '(nil t))
      (assert (eql (el-funcall reader) (eval-form form lexical))))))
;; A command's argument reader shares lexical cells with its body and
;; looks up dynamic bindings at invocation time.
(let ((*el-allow-compilation* nil))
  (flet ((invoke (name)
           (let* ((command (el-function (el-intern name)))
                  (reader (getf (el-lambda-info command) :interactive-entry)))
             (assert (and reader (miricl-compiler::compiler-primitive 26 reader)
                          (not (miricl-compiler::compiler-primitive 44 reader))))
             (apply command (funcall reader)))))
    (progv (list (el-intern "deferred-test-arg")) '(18)
      (assert (= 19 (invoke "deferred-test-dynamic-command")))
      (assert (equal '(11 11) (invoke "deferred-test-lexical-command")))
      (assert (equal '(12 12) (invoke "deferred-test-lexical-command"))))))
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
