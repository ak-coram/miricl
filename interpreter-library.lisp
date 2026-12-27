;;;; Minimal compilation uses the shared HIR frontend and portable FASLs,
;;;; without requiring the optimizing compiler or Wasm generation.
(defvar miricl-compiler:*compile-evaluations* nil)
(unless (documentation 'miricl-compiler:*compile-evaluations* 'variable)
  (setf (documentation 'miricl-compiler:*compile-evaluations* 'variable)
        "Leave NIL for interpreted evaluation in a compiler-free image."))

(defun miricl-compiler::compile-minimal-function (function name)
  (when (compiled-function-p function)
    (return-from miricl-compiler::compile-minimal-function function))
  (multiple-value-bind (source closure source-name) (function-lambda-expression function)
    ;; Existing source closures can own writable lexical cells and local macros.
    ;; Preserve their environments; newly created HIR closures capture HIR cells.
    (let ((miricl-compiler::*compiling-evaluation* t)
          (miricl-compiler::*hir-debug-info-enabled* t)
          (miricl-compiler::*hir-debug-write-types* t))
      (miricl-debugger::%inherit-definition function
        (if (and source (not closure))
            (let ((name (or name source-name)))
              (miricl-compiler::compiler-source-form source)
              (miricl-compiler::compiler-function-name name "function name")
              (let ((unit (miricl-compiler::lower-source-to-hir source name)))
                (miricl-compiler::hir-unit-function unit)))
            (miricl-compiler::compiler-primitive 0 function))))))

;; Resolve macro and LOAD-TIME-VALUE references into compact executable forms.
;; Preserve lexical cells and literal identity when compiling existing closures.
(defun compile (name &optional (definition nil suppliedp))
  ;; Detection precedes any enclosing handler's decision to muffle the
  ;; warning. A note or a declined SIGNAL of a non-warning sets no flag.
  (with-compilation-unit ()
  (let ((warnings nil) (failure nil)
        (miricl-debugger::*analysis* (when miricl-debugger:*compiler-notes* (make-hash-table :test 'eq)))
        (miricl-debugger::*phase* :compile)
        (miricl-debugger::*operation* :compile)
        (miricl-debugger::*definition* name)
        (miricl-debugger::*origin* (miricl-debugger::%computed-origin :compile definition)))
    (handler-bind ((warning (lambda (condition)
                              (setq warnings t)
                              (unless (typep condition 'style-warning) (setq failure t))))
                   (error (lambda (condition) (declare (ignore condition)) (setq warnings t failure t))))
      (values (%compile-definition name definition suppliedp) warnings failure)))))

(defun %compile-definition (name definition suppliedp)
  (when (and suppliedp (consp definition) (fboundp 'miricl-compiler::compiler-source-form))
    (miricl-compiler::compiler-source-form definition))
  (%%function-name-symbol name)
  (let* ((macro (and (symbolp name) (macro-function name)))
         (lambda-source-p (and suppliedp (consp definition) (eq (car definition) 'lambda)))
         (function
           (or (and lambda-source-p (fboundp '%compile-evaluation)
                    (%compile-evaluation definition name nil t))
               (let ((function
                       (cond ((not suppliedp) (or macro (fdefinition name)))
                             (lambda-source-p
                              ;; COERCE evaluates FUNCTION. Reuse the source
                              ;; preparation guard if native mode was declined.
                              (if (and (boundp 'miricl-compiler:*compile-evaluations*)
                                       miricl-compiler:*compile-evaluations*
                                       (not (eq miricl-compiler:*compile-evaluations* :interpreted)))
                                  (let ((miricl-compiler::*compiling-evaluation* t))
                                    (coerce definition 'function))
                                  (coerce definition 'function)))
                             ((functionp definition) definition)
                             (t (error 'type-error :datum definition :expected-type '(or function cons))))))
                 (if (fboundp 'miricl-compiler::compile-minimal-function)
                     (miricl-compiler::compile-minimal-function function name)
                     (%%compile 0 function))))))
    (when lambda-source-p
      (multiple-value-bind (body doc) (miricl-compiler::compiler-declaration-body (cddr definition))
        (%%debugger 29 function (miricl-debugger::%definition-data (second definition) body))
        (%%function-documentation function doc t)))
    (when name
      (if macro (setf (macro-function name) function)
          (setf (fdefinition name) function)))
    (or name function)))

;; Show the executable Lisp representation, or a native dispatch entry.
(defun %disassembly-lisp-size (source)
  ;; Measure the serialized code graph without compiling or bootstrapping the
  ;; compiler. This excludes the closure's environment and the FASL container.
  (let ((%fasl-records (make-array 16 :adjustable t :fill-pointer 0))
        (%fasl-seen (make-hash-table :test 'eq))
        (%file-load-values nil) (%file-object-effects nil)
        (%file-object-references nil) (%file-object-barriers nil))
    (%fasl-dump source)
    (length (%%compile 15 (coerce %fasl-records 'simple-vector) 0))))

(defun disassemble (fn)
  (let ((function
          (cond ((functionp fn) fn)
                ((and (consp fn) (eq (car fn) 'lambda)) (compile nil fn))
                (t (%%function-name-symbol fn) (fdefinition fn)))))
    (unless (eq function (%%generic-info function))
      (format t "~&; Generic function ~S~%" (generic-function-name function))
      (setq function (%current-discriminator function)))
    ;; Compile a temporary copy, leaving the named definition untouched.
    (unless (compiled-function-p function) (setq function (compile nil function)))
    (let ((code (%%compile 44 function)))
      (when code
        (miricl-compiler::disassemble-hir-code (car code) (cdr code))
        (return-from disassemble nil)))
    (multiple-value-bind (source closure name) (function-lambda-expression function)
      (let ((*print-readably* nil) (*print-circle* t)
            (*print-level* nil) (*print-length* nil))
        (format t "~&~S~%" (if source (list 'interpret source)
                                (list 'native-call (or name function))))
        (let ((size (if source (ignore-errors (%disassembly-lisp-size source))
                        (%%compile 26 function))))
          (cond (source
                 (if size (format t "; Packed Lisp code: ~D bytes (lexical environment excluded).~%" size)
                     (write-line "; Packed Lisp code size unavailable.")))
                (size (format t "; Wasm module: ~D bytes (literal data excluded).~%" size))
                (t (write-line "; Size unavailable for this runtime entry."))))
        (when (and (not source) (fboundp 'miricl-compiler::disassemble-native))
          ;; Prefer the retained listing and source map. Without one, a JS
          ;; host can recover both installed entries even at DEBUG 0.
          (flet ((show (code)
                   (when code
                     (miricl-compiler::disassemble-native (car code) (cdr code)))))
            (let ((code (%%compile 32 function)))
              (cond (code (show code))
                    ((js:available-p)
                     (show (%%javascript 61 function nil nil))
                     (let ((worker (%%javascript 61 function t nil)))
                       (when worker
                         (write-line "; Direct worker")
                         (show worker))))))))
        (when closure (write-line "; Lexical environment retained."))))
    nil))
