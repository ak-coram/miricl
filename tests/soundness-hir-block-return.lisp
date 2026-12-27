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
  ;; A token cannot replace the missing group or be an ordinary value
  ;; even after restoring the group.
  (dolist (wrong '(:multiple :single))
    (setf (hir-value-kind token) wrong)
    (dolist (writer (list #'emit-hir-code #'emit-native-module))
      (assert (handler-case (progn (funcall writer unit) nil)
                (compiler-input-error (c) (plusp (length (compiler-error-reason c)))))))
    (setf (hir-instruction-inputs local) inputs))
  (setf (hir-value-kind token) kind)
  ;; Corrupt the captured landing separately on each side of the wire.
  (let* ((landing (first (hir-instruction-attributes local)))
         (environment (hir-block-environment landing))
         (bad (emit-hir-code unit))
         (owner (svref (svref bad 1) 0))
         (blocks (unpack-hir-blocks (svref owner 5))))
    (setf (svref (svref blocks (hir-block-id landing)) 1) 0
          (svref owner 5) (pack-hir-blocks blocks))
    (dolist (reader (list #'load-hir-code #'compile-native-hir))
      (assert (handler-case (progn (funcall reader bad) nil)
                (hir-code-input-error (c) (plusp (length (hir-code-error-reason c)))))))
    (setf (hir-block-environment landing) nil)
    (dolist (writer (list #'emit-hir-code #'emit-native-module))
      (assert (handler-case (progn (funcall writer unit) nil)
                (hir-code-input-error (c) (plusp (length (hir-code-error-reason c)))))))
    (setf (hir-block-environment landing) environment))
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
  ;; Debug policy can retain a local token even without a capture.
  (dolist (level '(2 3))
    (let* ((*hir-debug-info-enabled* nil)
           (unit (lower-source-to-hir
                   `(lambda (x) (declare (optimize (debug ,level))) (block done (values x nil)))))
           (entry (hir-function-entry (first (hir-unit-functions unit))))
           (landing (first (hir-instruction-attributes (hir-block-terminator entry)))))
      (setf (hir-block-environment landing) nil)
      (let ((worker (load-hir-code (emit-hir-code unit))))
        (assert (equal (multiple-value-list (funcall worker 17)) '(17 nil))))))
  ;; An ordinary entry needs no restore. A conservative capture mark on
  ;; an otherwise local exit must preserve the entire group.
  (let* ((unit (lower-source-to-hir '(lambda (x) (block done (values x nil)))))
         (entry (hir-function-entry (first (hir-unit-functions unit))))
         (enter (find :block-enter (hir-block-instructions entry)
                      :key (lambda (ins) (hir-instruction-opcode ins))))
         (target (first (hir-instruction-attributes enter))))
    (setf (hir-block-environment entry) nil (hir-target-captured-p target) t)
    (multiple-value-bind (bytes literals) (emit-native-module unit)
      (multiple-value-bind (worker native) (compiler-primitive 17 bytes literals nil)
        (assert native)
        (assert (equal (multiple-value-list (funcall worker 17)) '(17 nil))))))
  ;; A public portable result register can hold the caller's own list.
  ;; Replace the unary VALUES wrapper with a copy of that register so
  ;; all three exits deliver its elements through the checked loader.
  (dolist (form '((values x) (throw 'done (values x)) (return-from done (values x))))
    (let ((unit (lower-source-to-hir
                  `(lambda (x invoke) (block done (funcall invoke (lambda () ,form)))))))
      (dolist (owner (hir-unit-functions unit))
        (dolist (block (hir-function-blocks owner))
          (dolist (ins (hir-block-instructions block))
            (when (and (eq (hir-instruction-opcode ins) :values)
                       (= 1 (length (hir-instruction-inputs ins))))
              (setf (hir-instruction-opcode ins) :copy)))))
      (let* ((worker (load-hir-code (emit-hir-code-checked unit)))
             (item (list :before))
             (packet (list :first item nil :last))
             (actual (multiple-value-list
                       (catch 'done
                         (funcall worker packet
                           (lambda (k)
                             (unwind-protect (funcall k)
                               (setf (car item) :after (second packet) :changed (cddr packet) nil))))))))
        (assert (and (eq (car item) :after) (eq (second packet) :changed)))
        (assert (and (eq (second actual) item) (equal actual (list :first item nil :last)))))))
  t)
