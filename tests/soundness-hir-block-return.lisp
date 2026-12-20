;; A captured BLOCK has both a local join and a nonlocal return. Only the
;; nonlocal return may omit its group, transferring zero values.
(let* ((unit (lower-source-to-hir
               '(lambda (x invoke)
                  (block done
                    (funcall invoke (lambda () (return-from done (values x))))
                    (values :local x)))))
       (exits (loop for owner in (hir-unit-functions unit) append
                (loop for block in (hir-function-blocks owner)
                      for end = (hir-block-terminator block)
                      when (eq (hir-instruction-opcode end) :block-return) collect end)))
       (local (find-if (lambda (end) (hir-instruction-attributes end)) exits))
       (escape (find-if (lambda (end) (null (hir-instruction-attributes end))) exits))
       (inputs (hir-instruction-inputs local))
       (token (second inputs))
       (kind (hir-value-kind token)))
  (setf (hir-instruction-inputs local) (subseq inputs 0 2))
  ;; Use the unchecked writer only to construct malformed stored code.
  (let ((bad (emit-hir-code-checked unit)))
    (dolist (reader (list #'load-hir-code #'compile-native-hir))
      (assert (handler-case (progn (funcall reader bad) nil)
                (hir-code-input-error (c) (plusp (length (hir-code-error-reason c))))))))
  ;; A misleading kind on the token must not make it the incoming group.
  (setf (hir-value-kind token) :multiple)
  (dolist (writer (list #'emit-hir-code #'emit-native-module))
    (assert (handler-case (progn (funcall writer unit) nil)
              (compiler-input-error (c) (plusp (length (compiler-error-reason c)))))))
  (setf (hir-value-kind token) kind (hir-instruction-inputs local) inputs)
  (dolist (omit '(nil t))
    (when omit
      (setf (hir-instruction-inputs escape) (subseq (hir-instruction-inputs escape) 0 2)))
    (let ((wire (emit-hir-code unit)))
      (multiple-value-bind (bytes literals) (emit-native-module unit)
        (multiple-value-bind (direct native) (compiler-primitive 17 bytes literals nil)
          (assert native)
          (dolist (worker (list direct (load-hir-code wire) (compile-native-hir wire)))
            (dolist (x '(nil 42))
              (assert (equal (multiple-value-list (funcall worker x #'funcall))
                             (unless omit (list x)))))
            (assert (equal (multiple-value-list (funcall worker 17 #'identity))
                           '(:local 17))))))))
  t)
