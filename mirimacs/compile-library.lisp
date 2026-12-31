;;;; Run only in the detached library compiler. Each native file exports
;;;; its load forms as closures. Loading that file in the clean editor must
;;;; neither initialize a package nor transplant the compiler's live state.
(in-package #:miriel)

(setq *editor-library-callbacks* (editor-preloaded-callbacks))

;; The clean dump deliberately precedes user and filesystem initialization.
;; Macros can load libraries such as Gnus which read delayed options. Use
;; the editor's normal defaults in this isolated build environment.
(let ((*el-evaluation-mode* :native))
  (el-funcall (el-intern "mirimacs--initialize-paths")))

;; Keep only the factories of functions still reachable in this compiler.
(setq *el-file-factories* (miricl-js:make-weak-hash-table :test 'eq :weakness :key))

(defvar *editor-library-macros* nil)
(defvar *editor-eval-and-compile* nil)

(defun editor-compile-macro (initializer)
  ;; A defmacro is visible to the rest of this file's expansion. Installing
  ;; it globally would hide an autoload in the next file, even though its
  ;; ordinary helper functions have never run. Use the actual native
  ;; initializer once, then retain only its expander in the file environment.
  ;; An explicit eval-and-compile also installs the definition globally.
  (let ((*el-undo-load* (if *editor-eval-and-compile* *el-undo-load* (list nil))))
    (unwind-protect
         (let* ((name (funcall initializer))
                (definition (el-symbol-function name)))
           (unless (el-guest-form-p definition "macro")
             (el-error "Expected macro definition for ~A" name))
           (let ((old (assoc name *editor-library-macros*)))
             (if old (setf (cdr old) (cdr definition))
                 (push (cons name (cdr definition)) *editor-library-macros*))))
      (unless *editor-eval-and-compile* (el-undo-load)))))

(defun editor-expand-compile-body (forms)
  ;; The explicit eval in byte-run.el sees the global macro definitions.
  ;; Expand its input in this file's environment before crossing into eval.
  (let ((body (cons (el-intern "progn") forms)))
    (if *editor-library-macros*
        (el-funcall (el-intern "macroexpand-all") body (copy-alist *editor-library-macros*))
        body)))

(defun editor-compile-constant (&rest forms)
  (el-quote (eval-form (editor-expand-compile-body forms) *el-lexical*)))

(defun editor-compile-and-run (&rest forms)
  (let ((body (editor-expand-compile-body forms))
        (*el-file-expander* nil))
    (eval-form body (and *el-lexical* (or *el-local-specials* t)))
    body))

(defun editor-expand-library-form (form &optional top-level)
  ;; byte-run.el's source definitions quote both eval-* forms. In a file
  ;; compilation eval-and-compile also needs a run-time copy. At top level
  ;; walk its children in order so new macros are visible to their siblings.
  (let* ((*editor-library-macros* (if *editor-eval-and-compile*
                                     (car *editor-eval-and-compile*) *editor-library-macros*))
         (environment (acons (el-intern "eval-and-compile")
                             (unless top-level #'editor-compile-and-run)
                             *editor-library-macros*))
         (*el-file-expander* nil) (*el-library-initializer* nil)
         (*el-deferred-functions* (list nil))
         (key (el-intern "macroexpand-all-environment"))
         seen)
    (when *editor-library-macros*
      (push (cons (el-intern "eval-when-compile") #'editor-compile-constant) environment))
    ;; Both ordinary and compiler macros can pass the current environment
    ;; to macroexpand. A top-level require runs outside this binding.
    (progv (list key) (list (el-binding-value key (copy-alist *editor-library-macros*)))
      (loop
        (setq form (el-macroexpand form environment t))
        (let* ((name (and (consp form) (symbolp (car form)) (car form)))
               (handler (and name (el-get name (el-intern "compiler-macro")))))
          (unless handler (return form))
          (let ((next (el-funcall (el-intern "macroexp--compiler-macro") handler form)))
            (when (eq next form) (return form))
            (push form seen)
            (when (member next seen :test #'el-equal)
              (el-error "Recursive compiler macro expansion of ~A" name))
            (setq form next)))))))

(defun editor-static-defalias-p (form)
  (and (el-guest-form-p form "defalias")
       (el-guest-form-p (second form) "quote") (el-literal-form-p (second form))
       (symbolp (second (second form)))))

(defun editor-macro-cons-p (value)
  (and (el-guest-form-p value "cons") (= (el-list-length value) 3)
       (equal (second value) (el-quote (el-intern "macro")))))

(defun editor-library-defalias (form)
  ;; GNU byte-compile-file-form-defalias compiles a quoted lambda as a
  ;; function or macro in the file's dialect. Other quotes remain data.
  (let* ((value (third form))
         (macro (editor-macro-cons-p value))
         (arg (if macro (third value) value))
         (body (and (el-guest-form-p arg "quote") (el-literal-form-p arg) (second arg))))
    (when (and (not macro) (el-guest-form-p body "macro"))
      (setq macro t body (cdr body)))
    (if (and (el-guest-form-p body "lambda") (consp (cdr body)))
        (let ((fn (list (el-intern "function") body)))
          (list* (car form) (second form)
                 (if macro (list (el-intern "cons") (el-quote (el-intern "macro")) fn) fn)
                 (cdddr form)))
        form)))

(defun editor-note-library-form (form)
  ;; See the top-level handlers in bytecomp.el. Register macro definitions
  ;; and their properties, without evaluating unrelated initializers.
  (and (consp form)
       (cond
         ((el-guest-form-p form "require") :run)
         ((el-guest-form-p form "defmacro") :macro)
         ((editor-static-defalias-p form)
          (let ((name (second (second form))) (value (third form)))
            (cond ((or (editor-macro-cons-p value)
                       (and (el-guest-form-p value "quote") (el-literal-form-p value)
                            (el-guest-form-p (second value) "macro")))
                   :macro)
                  ;; A statically recognized function definition masks an
                  ;; earlier macro in the same file. An alias need not.
                  ((and *editor-library-macros* (el-guest-form-p value "function")
                        (el-guest-form-p (second value) "lambda"))
                   (let ((old (assoc name *editor-library-macros*)))
                     (when old (setf (cdr old) nil)))))))
         ((and (el-guest-form-p form "autoload") (every #'el-literal-form-p (cdr form))
               (member (el-literal-value (sixth form)) (list t (el-intern "macro"))))
          :run)
         ((and (or (el-guest-form-p form "define-symbol-prop")
                   (el-guest-form-p form "function-put"))
               (= (el-list-length form) 4)
               (el-literal-form-p (second form)) (el-literal-form-p (third form))
               (or (el-literal-form-p (fourth form)) (el-guest-form-p (fourth form) "function")
                   (el-guest-form-p (fourth form) "lambda")))
          :property))))

(defun editor-run-library-form (unit action form)
  (let ((*el-deferred-functions* (list nil))
        (entries (make-array 1 :fill-pointer 0)))
    (progv '(*editor-library-entries*) (list entries)
      (funcall (miricl-compiler::native-initializer-function unit)))
    (let ((initializer (aref entries 0)))
      (cond ((eq action :macro) (editor-compile-macro initializer))
            ((eq action :property)
             ;; Explicit eval-and-compile also writes the underlying plist.
             ;; Keep the very same value, including any compiled function.
             (let ((value (when *editor-eval-and-compile* (funcall initializer))))
               (let ((*el-plists* *el-plist-overrides*))
                 (if *editor-eval-and-compile*
                     (el-put (el-literal-value (second form)) (el-literal-value (third form)) value)
                     (funcall initializer)))))
            (t (funcall initializer))))))

(defun editor-library-unit (emit)
  ;; The same receiver accepts the file header and each native initializer.
  ;; It is bound only while installing the file in a build VM.
  (el-hir-unit nil
    (lambda ()
      (el-hir-call 'vector-push-extend (funcall emit)
                   (el-hir-call 'symbol-value (el-hir-constant '*editor-library-entries*))))
    nil))

(defun editor-compile-library (path output)
  (multiple-value-bind (source codes) (el-read-library path)
    (unless source (error "Missing source for ~A" path))
    (let* ((*el-source-codes* (and codes (cons source codes)))
           (*el-evaluation-mode* :native) (*el-deferred-functions* nil)
           (*el-compiling-library* t) (*el-loading* (cons path *el-loading*))
           (*editor-library-macros* nil) (*editor-eval-and-compile* nil)
           (*el-plist-overrides* (make-hash-table :test 'eq))
           (lexical (source-lexical-p source nil))
           (shorthands (el-file-shorthands source))
           (records (make-array 32 :adjustable t :fill-pointer 0))
           (seen (make-hash-table :test 'eq))
           (batch (list nil (make-hash-table) (make-hash-table :test 'eq)))
           (roots nil)
           (miricl-compiler::*location-dictionary* (make-hash-table :test 'equal)))
      ;; Use the same literal graph and ordered native emission as COMPILE-FILE.
      ;; Resolve the file compiler's private bootstrap symbols in this VM.
      (flet ((file-symbol (name) (miricl-compiler::compiler-primitive 10 1 name)))
        (let ((dump (file-symbol "%FASL-DUMP")))
          (progv (mapcar #'file-symbol '("%FASL-RECORDS" "%FASL-SEEN" "%FILE-COLLECT-OBJECT-REFERENCES"))
              (list records seen nil)
            (labels ((queue (unit)
                       (let ((entry (miricl-compiler::queue-native-file-entry batch unit nil nil)))
                         (unless entry (error "Cannot compile native initializer for ~A" path))
                         (push (editor-dump-library-entry entry batch records seen dump) roots)))
                     (emit (form)
                       (let* ((*el-current-range* (el-form-range form))
                              (expanded (editor-expand-library-form form t)))
                         (when (consp expanded) (el-list-length expanded))
                         (cond
                           ;; File loading discards top-level values. Expansion
                           ;; has already run eval-when-compile, whose result
                           ;; can refer to functions private to the build VM.
                           ((el-literal-form-p expanded) nil)
                           ;; GNU defmacro wraps defalias and its property
                           ;; declarations in prog1. Each sibling must see the macro.
                           ((or (el-guest-form-p expanded "progn")
                                (and (el-guest-form-p expanded "prog1") (cdr expanded))
                                (el-guest-form-p expanded "with-no-warnings")
                                (el-guest-form-p expanded "internal--with-suppressed-warnings")
                                (el-guest-form-p expanded "eval-and-compile"))
                            (when (member expanded *el-lowering-path*) (el-signal "circular-list" (list expanded)))
                            ;; Expand a whole eval-and-compile with the file
                            ;; bindings in effect on entry. New definitions
                            ;; are also live while running its children.
                            (let ((*el-lowering-path* (cons expanded *el-lowering-path*))
                                  (*editor-eval-and-compile*
                                    (or *editor-eval-and-compile*
                                        (and (el-guest-form-p expanded "eval-and-compile")
                                             (list (copy-alist *editor-library-macros*))))))
                              (dolist (child (copy-list
                                              (if (el-guest-form-p expanded "internal--with-suppressed-warnings")
                                                  (cddr expanded) (cdr expanded))))
                                (emit child))))
                           (t
                            (when (editor-static-defalias-p expanded)
                              (setq expanded (editor-library-defalias expanded)))
                            (let ((unit
                                    (editor-library-unit
                                     (lambda ()
                                       (el-hir-closure nil nil
                                         (lambda ()
                                           (let ((*el-library-initializer* miricl-compiler::*hir-function*)
                                                 (*el-file-expander* #'editor-expand-library-form))
                                             (el-hir-at-source expanded nil
                                               (lambda () (el-lower-expanded expanded nil))))))))))
                              ;; Freeze literals before executing compile-time effects.
                              (queue unit)
                              (let ((action (editor-note-library-form expanded)))
                                (when (or *editor-eval-and-compile* action)
                                  (editor-run-library-form unit action expanded)))))))
                       ;; EVAL-SOURCE owns the reader, dialect and source ranges.
                       nil))
              (queue (editor-library-unit (lambda () (el-hir-constant (list path lexical shorthands)))))
              (let ((names (el-intern "read-symbol-shorthands")))
                (progv (cons names (mapcar #'el-intern '("current-load-list" "load-file-name"
                                                        "load-in-progress" "noninteractive")))
                    (list (el-binding-value names shorthands) (list path) path t t)
                  (eval-source source :mode :native :file path :lexical lexical :include #'emit)))
              (setq roots (nreverse roots))
              (miricl-compiler::emit-native-file-entries batch roots)
              (miricl-compiler::write-compact-file output roots (coerce records 'simple-vector))))))))
  (values))
(in-package #:cl-user)
(values)
