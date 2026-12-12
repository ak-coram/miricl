;; A real context register is a legal index but cannot serve as a Lisp value.
;; The erroneous operand is ignored by the callee if ingress fails to check it.
(let ((good (compile-hir '(lambda (target x) (funcall target x x x x))))
      (callee (lambda (&rest ignored) (declare (ignore ignored)) (values :ok nil))))
  (loop for position from 1 to 5 always
    (let* ((unit (lower-source-to-hir '(lambda (target x) (funcall target x x x x))))
           (root (first (hir-unit-functions unit)))
           (call (find :call
                   (mapcan (lambda (block) (copy-list (hir-block-instructions block)))
                           (hir-function-blocks root))
                   :key (lambda (item) (hir-instruction-opcode item)))))
      (setf (nth position (hir-instruction-inputs call)) (hir-function-environment root))
      (and (handler-case
               (progn (funcall (load-hir-code (emit-hir-code-checked unit)) callee 1) nil)
             (hir-code-input-error (c)
               (plusp (length (hir-code-error-reason c)))))
           (equal (multiple-value-list (funcall good callee 1)) '(:ok nil))))))
