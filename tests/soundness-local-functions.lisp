;; Exercise the source evaluator used during compiler preparation, where
;; public EVAL's earlier source validation would hide a malformed spine.
(let ((*compiling-evaluation* t)
      (cycle (list '(declare))))
  (setf (cdr cycle) cycle)
  (flet ((reject (form)
           (assert (handler-case (progn (eval form) nil)
                     (type-error (condition)
                       (and (consp (type-error-datum condition))
                            (type-error-expected-type condition)))))
           (assert (equal (multiple-value-list
                            (eval '(flet ((local () (return-from local (values :ok nil))))
                                     (local))))
                          '(:ok nil)))))
    (dolist (op '(flet labels))
      (dolist (bad (list (cons :head :tail) cycle))
        (reject (list op bad nil))
        (reject (list op (list (list 'local bad nil)) nil))
        (reject (list op (list (list* 'local nil bad)) nil)))))
  ;; A supplied lexical environment must be valid even when a form
  ;; needs no lookup. A valid closure still observes shared bindings.
  (let ((env (compiler-primitive 3 nil 'local-value)))
    (dolist (bad (list (cons (first env) :dotted) cycle))
      (assert (handler-case (progn (compiler-primitive 7 bad :constant) nil)
                (hir-code-input-error (c) (plusp (length (hir-code-error-reason c)))))))
    (let ((read-value (compiler-primitive 7 env '(function (lambda () local-value)))))
      (compiler-primitive 7 env '(setq local-value :changed))
      (assert (eq (funcall read-value) :changed))))
  ;; Documentation on a source closure must leave the lexical BLOCK NIL
  ;; target intact. Miricl also preserves that live target through COMPILE.
  (dolist (callable '(callback (compile nil callback)))
    (assert (equal (multiple-value-list
                     (eval `(block nil
                              (let ((callback (lambda (&optional (x :ok))
                                                "Leave the enclosing block."
                                                (return (values x nil)))))
                                (funcall ,callable)
                                :missed))))
                   '(:ok nil))))
  t)
