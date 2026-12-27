;; A real context register is a legal index but cannot serve as a Lisp value.
;; Poison each call input in turn and check recovery, including primary
;; calls on a warmed constructor with fixed and variable operand counts.
(flet ((check (source count callee valid)
         (let ((good (compile-hir source)))
           (dotimes (i 3) (assert (funcall valid (multiple-value-list (funcall good callee 1)))))
           (loop for position from 1 to (1+ count) always
             (let* ((unit (lower-source-to-hir source))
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
                    (funcall valid (multiple-value-list (funcall good callee 1)))))))))
  (and (check '(lambda (target x) (funcall target x x x x)) 4
              (lambda (&rest ignored) (declare (ignore ignored)) (values :ok nil))
              (lambda (values) (equal values '(:ok nil))))
       (loop for keys in '((:p x) (:p x :q nil)) always
         (check `(lambda (target x)
                   (values (funcall target 'soundness-constructor-callback::site-record ,@keys)))
                (1+ (length keys)) #'make-instance
                (lambda (values)
                  (and (null (rest values))
                       (= 1 (slot-value (first values) 'soundness-constructor-callback::payload))))))))
