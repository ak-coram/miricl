;;;; Shared guest compiler bootstrap, run by the CL or Node Wasm host.
(in-package #:miricl-compiler)

(defvar *image-sources* nil)
(defvar *image-runtime-sources* nil)

(defun install-image-kernels (kernels)
  ;; Library replay installs source functions before the HIR frontend is
  ;; available. Compile each seed independently so calls see later native
  ;; replacements through the global bindings.
  (let ((temporary (make-hash-table :test 'equal)))
    (flet ((restore (name)
             (let ((entry (gethash name temporary)))
               (when (and entry (eq (fdefinition name) (cdr entry)))
                 (setf (fdefinition name) (car entry))
                 (remhash name temporary)))))
      (unwind-protect
          (progn
            (let ((*gensym-counter* *gensym-counter*))
              (dolist (entry *image-sources*)
                (let ((name (first entry)))
                  (unless (gethash name *native-compiler-functions*)
                    (let ((original (fdefinition name))
                          (hir (handler-case (compile-hir-in-environment (second entry) nil name)
                                 (error (condition)
                                   (error "Cannot prepare compiler seed ~S: ~A" name condition)))))
                      (setf (gethash name temporary) (cons original hir)
                            (fdefinition name) hir))))))
            ;; FUNCTION-LAMBDA-EXPRESSION cannot recover source from HIR.
            ;; Restore the whole block just as the native installer needs it.
            (dolist (name kernels)
              (unless (gethash name *native-compiler-functions*)
                (dolist (member (or (assoc name *native-compiler-blocks* :test #'equal) (list name)))
                  (restore member))
                (multiple-value-bind (installed unsupported) (install-compiler-kernels (list name))
                  (unless (and (null unsupported) (equal installed (list name)))
                    (error "Compiler kernel installation failed for ~S: ~S" name unsupported))))))
        ;; Leave completed native installations intact, including on retry.
        (dolist (entry *image-sources*) (restore (first entry)))))))

(defun bootstrap-compiler-native-functions ()
  ;; Keep the original sources across a retry, including functions already
  ;; installed by a partially successful run.
  (unless *image-sources*
    (setq *image-sources*
      (mapcar (lambda (name)
                (multiple-value-bind (source captured) (compiler-function-source name)
                  (unless (and source (not captured))
                    (error "Compiler image function has no closed source: ~S" name))
                  (list name (compiler-source-policy source))))
              *native-compiler-seeds*)))
  (unless *image-runtime-sources*
    (setq *image-runtime-sources*
      (mapcar (lambda (name)
                (multiple-value-bind (source captured) (function-lambda-expression (fdefinition name))
                  (unless (and source (not captured))
                    (error "Native runtime image function has no closed source: ~S" name))
                  (list name source)))
              *native-runtime-image-functions*)))
  ;; The same seed identities serve the kernel installer and the full ordered
  ;; shipping corpus. Only the disposable modules use this speed policy.
  (let* ((seeds (coerce *native-compiler-seeds* 'vector))
         (kernels (remove-duplicates
                    (append (loop for block in *native-compiler-blocks* append block)
                            (loop for range in *image-kernel-ranges* append
                              (loop for i from (car range) below (cdr range) collect (aref seeds i))))
                    :from-end t :test #'equal))
         (*compiler-bootstrapping* :image-kernels))
    (progv (list (compiler-primitive 10 1 "%SIZE-DEFAULT-POLICY"))
        (list (native-size-policy '((declare (optimize (speed 3) (space 1)))) (compiler-primitive 52 nil)))
      (install-image-kernels kernels)
      ;; HIR also satisfies COMPILED-FUNCTION-P. Both dynamic hosts retain
      ;; the byte size of the actual native module on its installed entries.
      (loop for name in kernels do
        (unless (and (gethash name *native-compiler-functions*)
                     (plusp (or (compiler-primitive 26 (fdefinition name)) 0)))
          (error "Compiler kernel ~S has no installed native code." name)))))
  (values))

(defun bootstrap-compiler-image (&optional (output "/compiler-image.lisp"))
  ;; Use the package's compact SPACE default while emitting shipped sources.
  ;; Source declarations and the guest's other policy qualities still apply.
  (let ((*compiler-bootstrapping* t))
    (progv (mapcar (lambda (name) (compiler-primitive 10 1 name))
        '("%FASL-RECORDS" "%FASL-SEEN" "%FILE-LOAD-VALUES" "%SIZE-DEFAULT-POLICY"))
      (list (make-array 32 :adjustable t :fill-pointer 0) (make-hash-table :test 'eq) nil
            (native-size-policy '((declare (optimize (space 3)))) (compiler-primitive 52 nil)))
      (let ((names nil) (codes nil) (roots nil)
            (dump (symbol-function (compiler-primitive 10 1 "%FASL-DUMP"))))
        ;; Reserve the implicit CDR ordinal before dumping any module literals.
        (funcall dump nil)
        ;; This second compilation uses the already self-compiled frontend and emitter.
        ;; The compiler owns its sealed internal bindings. Runtime entries stay
        ;; in separate singleton modules; private runtime calls retain their live
        ;; bindings while standard CL calls use their ANSI definitions. Factories preserve
        ;; the actual private symbols and general (including SETF) function names.
        (dolist (sources (cons *image-sources* (mapcar #'list *image-runtime-sources*)))
          (let* ((*outlining-compiler-payload* (eq sources *image-sources*))
                 (*wasm-bootstrap-direct-workers* t)
                 (definitions
                   (mapcar (lambda (entry) (list* 'defun (first entry) (cdr (second entry)))) sources))
                 (*hir-grouped-module-definitions* (and (eq sources *image-sources*) definitions))
                 (unit (compile-module-to-hir definitions :inline (eq sources *image-sources*))))
            (multiple-value-bind (code literals)
                (let ((*wasm-reference-image-unit* (and (eq sources *image-sources*) unit)))
                  (emit-native-module-checked unit nil t nil *wasm-reference-image-unit*))
              ;; One factory shares the module's literals and closes over its
              ;; internal function bindings. Runtime startup recreates the
              ;; same entries from the retained literal graph.
              (let ((entries (funcall (compiler-primitive 17 code literals nil))))
                ;; Instantiate without installing another compiler generation.
                (unless (every (lambda (entry) (compiled-function-p (cdr entry))) entries)
                  (error "Module compiler output contains an uncompiled entry"))
                (let ((entry-names (mapcar #'car entries)))
                  (unless (equal entry-names (mapcar #'first sources))
                    (error "Factory entries differ from the ordered source names."))
                  (when (eq sources *image-sources*)
                    (let ((compile-entry (cdr (assoc 'compile-native entries))))
                      (unless (= 42 (funcall (funcall compile-entry '(lambda (x) (+ x 2))) 40))
                        (error "Module-compiled compiler failed its compilation check.")))
                    ;; Record the actual installed identities using the same
                    ;; symbol domains as the factory's FASL literals.
                    (setf names
                      (mapcar (lambda (name)
                                (let* ((symbol (if (consp name) (second name) name))
                                       (package (symbol-package symbol))
                                       (text (symbol-name symbol)))
                                  (list (and package (package-name package))
                                        (if (consp name) (list :setf text) text)
                                        (if package 0 (compiler-primitive 9 symbol)))))
                              entry-names)))))
              (push (coerce code 'list) codes)
              (push (funcall dump (list :module literals)) roots))))
        (with-open-file (out output :direction :output :if-exists :supersede)
          (let ((*print-readably* t) (*print-pretty* nil) (*print-circle* t) (*print-base* 10) (*print-radix* nil))
            (write (list names (nreverse codes) (nreverse roots)
              (coerce (symbol-value (compiler-primitive 10 1 "%FASL-RECORDS")) 'list)) :stream out)))))
    (values)))
