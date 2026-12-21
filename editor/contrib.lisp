;;;; Run the guest compiler's syntax walker in the lexical environment
;;;; supplied by Swank or Slynk. No code generation or load-time evaluation.
(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defvar *miricl-expansion-variables*
  (mapcar (lambda (name) (miricl-compiler::compiler-primitive 10 1 name))
          '("%COMPILATION-COMPLETE" "%FILE-COMPILING" "%FILE-HIR-PARAMETERS"
            "%COMPILER-SOURCE-PATH" "%LEXICAL-DEBUG")))

(defun miricl-expand-form (form environment &optional observer)
  (let* ((walk (miricl-compiler::compiler-primitive 10 1 "%COMPILE-FORM"))
         (miricl-debugger::*origin* nil)
         (miricl-debugger::*reference-observer* observer)
         (hook *macroexpand-hook*)
         (remaining 8192)
         (*macroexpand-hook*
           (lambda (expander input env)
             ;; An interpreted expander or observer can itself contain
             ;; macros. Their implementation is outside the source walk.
             (let ((*macroexpand-hook* hook)
                   (miricl-debugger::*reference-observer* nil))
               (when (minusp (decf remaining))
                 (error "Exceeded the editor limit of 8192 macro expansions."))
               (let ((result (funcall hook expander input env)))
                 (when (and observer (not (eq input result)))
                   (funcall observer :macro input env))
                 result)))))
    ;; Resolve the compiler's private variables by bootstrap identity.
    ;; Request ordinary syntax for lambdas and preserve literal parameters.
    (progv *miricl-expansion-variables* '(nil :macroexpand t nil nil)
      (funcall walk form environment))))

(defimplementation macroexpand-all (form &optional env)
  (miricl-expand-form form env))

#+miricl-swank-build
(defimplementation collect-macro-forms (form &optional env)
  ;; The portable implementation tries to COMPILE the expansion, which
  ;; can evaluate LOAD-TIME-VALUE and loses the EQ identities needed by
  ;; macrostep. Inspect actual executable occurrences in the same walk.
  (let ((macros nil) (compiler-macros nil) (hook *macroexpand-hook*)
        (source (make-hash-table :test 'eq)) (pending (list form)))
    ;; Only forms present in the displayed expansion can have positions.
    ;; Skip compiler-generated helpers and handle shared and cyclic data.
    (loop while pending do
      (let ((item (pop pending)))
        (when (and (consp item) (not (gethash item source)))
          (setf (gethash item source) t)
          (push (cdr item) pending)
          (push (car item) pending))))
    (flet ((observe (kind input environment)
             (when (and (gethash input source) (symbolp (car input)))
               (case kind
                 (:macro (pushnew input macros))
                 (:form
                  (when (and (compiler-macro-function (car input) environment)
                             (not (macro-function (car input) environment)))
                    (let ((miricl-debugger::*reference-observer* nil)
                          (*macroexpand-hook* hook))
                      (when (nth-value 1 (compiler-macroexpand-1 input environment))
                        (pushnew input compiler-macros)))))))))
      ;; Macrostep also accepts incomplete forms. Retain any locations
      ;; already collected when an expander declines the surrounding form.
      (ignore-errors (miricl-expand-form form env #'observe)))
    (values macros compiler-macros)))

(defun miricl-class-symbols (name package)
  ;; A DEFSTRUCT with :TYPE has a descriptor but no class. Binding names
  ;; come from the installed definition, never from guessed name prefixes.
  (check-type name symbol)
  (let* ((class (find-class name nil))
         (structure (if class (and (typep class 'structure-class) class)
                        (get name (miricl-compiler::compiler-primitive 10 1 "%TYPED-STRUCTURE"))))
         (names (list name)))
    (flet ((include-bindings (functions)
             (miricl-compiler::compiler-list-length functions "editor class bindings")
             (dolist (function functions)
               (when (and function (fboundp function))
                 (let ((symbol (if (consp function) (second function) function)))
                   (when (eq symbol (find-symbol (symbol-name symbol) package))
                     (pushnew symbol names)))))))
      (cond (structure
             (let ((query (miricl-compiler::compiler-primitive 10 1 "%GET")))
               (include-bindings (funcall query structure :struct-functions))
               (include-bindings (funcall query structure :struct-accessors))))
            (class
             (dolist (slot (miricl-mop:class-direct-slots class))
               (include-bindings (miricl-mop:slot-definition-readers slot))
               (include-bindings (miricl-mop:slot-definition-writers slot))))
            (t (error "No class or structure named ~S." name))))
    (nreverse names)))

(defun miricl-symbol-package-names (symbol)
  (let ((string (symbol-name symbol)))
    (loop for package in (list-all-packages)
          ;; Another connection can delete a package between iterations.
          for name = (miricl-threads:without-interrupts
                       (let ((name (package-name package)))
                         (when (and name (eq symbol (find-symbol string package)))
                           name)))
          when name collect name)))

(defun miricl-indentation-changes (previous force package scan)
  ;; A full scan resends all current hints, including the packages in
  ;; which a macro is accessible. Keep the old table until we have also
  ;; retracted hints for macros that lost their &BODY argument.
  (if force
      (let* ((packages (list-all-packages))
             (cache (make-hash-table :test 'eq))
             (delta (funcall scan cache t nil)))
        (maphash (lambda (symbol old)
                   (when (and old (not (gethash symbol cache)))
                     (let ((names (miricl-symbol-package-names symbol)))
                       (when names (push (list (string-downcase symbol) nil names) delta)))))
                 previous)
        ;; A package created during this scan will trigger another refresh.
        (values delta cache packages))
      (values (funcall scan previous nil package) previous nil)))
