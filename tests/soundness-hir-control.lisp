;; Five PROGV bindings put the SPECIAL beyond the lookup prefix. Fresh
;; names displace cached entries without relying on particular symbol IDs.
;; After the inner miss, four unbound shadows still hide the outer cells.
(let* ((names (loop repeat 5 collect (make-symbol "BOUND")))
       (head (car (last names)))
       (misses (loop repeat 64 collect (make-symbol "PROBE")))
       (source '(lambda (names head misses)
                  (let ((*soundness-cache-parent* :outer)
                        (shadows (cons '*soundness-cache-parent* (cddr names))))
                    (declare (special *soundness-cache-parent*))
                    (progv names names
                      (dolist (probe misses)
                        (assert (not (boundp probe)))
                        (assert (and (boundp head) (eq (symbol-value head) head)))
                        (assert (eq *soundness-cache-parent* :outer))
                        (progv shadows nil
                          (assert (not (boundp probe)))
                          (assert (not (boundp '*soundness-cache-parent*)))
                          (assert (not (boundp head)))
                          (setf (symbol-value head) probe)
                          (assert (eq (symbol-value head) probe)))
                        (assert (eq (symbol-value head) head))
                        (makunbound head)
                        (assert (not (boundp head)))
                        (setf (symbol-value head) head))
                      (and (eq (symbol-value head) head)
                           (eq *soundness-cache-parent* :outer))))))
       (wire (emit-hir-code (lower-source-to-hir source))))
  (unwind-protect
       (progn
         (setf (symbol-value head) :global)
         (dolist (worker (list (load-hir-code wire) (compile-native-hir wire)))
           (assert (funcall worker names head misses))
           (assert (eq (symbol-value head) :global))))
    (makunbound head))
  (values))

;; Semantic HIR has no delivery flags. A legal packed selector must
;; still match its operand count. Check both control families and both
;; consumers, then recover with a copied wire program.
(dolist (scenario
         '((:control-call
            (lambda () (values (handler-case (values 1 nil 3)
                                 (:no-error (x y z) (values (+ x z) y)))
                               :end))
            6 (4 :end))
           (:restart-signal
            (lambda () (values (restart-case (signal "normal")
                                 (recover () :other))
                               :end))
            3 (nil :end)))
         t)
  (destructuring-bind (opcode expression wrong-arity expected) scenario
    (let* ((unit (lower-source-to-hir expression))
           (ins (loop for f in (hir-unit-functions unit) thereis
                  (loop for b in (hir-function-blocks f) thereis
                    (find opcode (hir-block-instructions b)
                          :key (lambda (item) (hir-instruction-opcode item))))))
           (attributes (hir-instruction-attributes ins)))
      (dolist (mode (list 8 16 wrong-arity))
        (setf (hir-instruction-attributes ins) (list mode))
        (dolist (writer (list #'emit-native-module #'emit-hir-code))
          (assert (handler-case (progn (funcall writer unit) nil)
                    (compiler-input-error (c) (plusp (length (compiler-error-reason c)))))))
        (unless (= mode 8)
          (let ((bad (emit-hir-code-checked unit)))
            (dolist (reader (list #'load-hir-code #'compile-native-hir))
              (assert (handler-case (progn (funcall reader bad) nil)
                        (hir-code-input-error (c) (plusp (length (hir-code-error-reason c))))))))))
      ;; The actual :NO-ERROR receiver always needs all arguments even
      ;; when used in another structurally legal mode with a scalar result.
      (setf (hir-instruction-attributes ins)
            (if (eq opcode :control-call) '(0) attributes))
      (let ((wire (copy-hir-code (validate-hir-code (emit-hir-code unit)))))
        (dolist (worker (list (load-hir-code wire) (compile-native-hir wire)))
          (assert (equal (multiple-value-list (funcall worker)) expected)))))))
