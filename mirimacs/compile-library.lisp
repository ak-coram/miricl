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

(defun editor-compile-and-run (&rest forms)
  (let ((body (cons (el-intern "progn") forms))
        (*el-file-expander* nil))
    (eval-form body (and *el-lexical* (or *el-local-specials* t)))
    body))

(defun editor-expand-library-form (form &optional top-level)
  ;; byte-run.el's source definitions quote both eval-* forms. In a file
  ;; compilation eval-and-compile also needs a run-time copy. At top level
  ;; walk its children in order so new macros are visible to their siblings.
  (let ((environment (list (cons (el-intern "eval-and-compile")
                                 (unless top-level #'editor-compile-and-run))))
        (*el-file-expander* nil) (*el-library-initializer* nil)
        (*el-deferred-functions* (list nil)) seen)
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
          (setq form next))))))

(defun editor-compile-time-form-p (form)
  ;; See the top-level handlers in bytecomp.el. Register macro definitions
  ;; and their properties, without evaluating unrelated initializers.
  (and (consp form)
       (or (el-guest-form-p form "require")
           (el-guest-form-p form "defmacro")
           (and (el-guest-form-p form "defalias")
                (let ((value (third form)))
                  (or (and (el-guest-form-p value "cons")
                           (equal (second value) (el-quote (el-intern "macro"))))
                      (and (el-guest-form-p value "quote")
                           (el-guest-form-p (second value) "macro")))))
           (and (or (el-guest-form-p form "define-symbol-prop")
                    (el-guest-form-p form "function-put")
                    (and (el-guest-form-p form "autoload") (sixth form)))
                (every (lambda (value)
                         (or (el-self-evaluating-p value)
                             (el-guest-form-p value "quote")
                             (el-guest-form-p value "function")))
                       (cdr form))))))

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
                     (emit (form &optional run)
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
                            (let ((*el-lowering-path* (cons expanded *el-lowering-path*)))
                              (dolist (child (copy-list
                                              (if (el-guest-form-p expanded "internal--with-suppressed-warnings")
                                                  (cddr expanded) (cdr expanded))))
                                (emit child (or run (el-guest-form-p expanded "eval-and-compile"))))))
                           (t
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
                              (when (or run (editor-compile-time-form-p expanded))
                                (let ((*el-deferred-functions* (list nil))
                                      (entries (make-array 1 :fill-pointer 0)))
                                  (progv '(*editor-library-entries*) (list entries)
                                    (funcall (miricl-compiler::native-initializer-function unit)))
                                  (funcall (aref entries 0))))))))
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
