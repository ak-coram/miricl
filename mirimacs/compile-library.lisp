;;;; Run only in the detached library compiler. Each native file exports
;;;; its load forms as closures. Loading that file in the editor must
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
(defvar *editor-ccl-programs* nil)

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

(defun editor-note-ccl-program (form expansion)
  ;; GNU define-ccl-program binds the vector produced by ccl-compile
  ;; once, then uses it for both defconst and register-ccl-program.
  ;; Capture that exact result, including under a conditional initializer.
  (let* ((bindings (and (el-guest-form-p expansion "let") (consp (cdr expansion))
                        (second expansion)))
         (binding (and (consp bindings) (null (cdr bindings)) (car bindings))))
    (unless (and (consp (cdr form)) (el-symbol-p (second form))
                 (eql (el-constructor-length binding) 2) (el-vector-p (second binding)))
      (error "Unrecognized CCL definition in ~A: ~S" *el-source-file* form))
    (push (cons (second form) (second binding)) *editor-ccl-programs*)))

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
        (let ((expanded (el-macroexpand form environment t)))
          (when (el-guest-form-p form "define-ccl-program")
            (editor-note-ccl-program form expanded))
          (setq form expanded))
        (let* ((name (and (consp form) (symbolp (car form)) (car form)))
               (handler (and name (el-get name (el-intern "compiler-macro")))))
          (unless handler (return form))
          (let ((next (el-funcall (el-intern "macroexp--compiler-macro") handler form)))
            (when (eq next form) (return form))
            (push form seen)
            (when (member next seen :test #'el-equal)
              (el-error "Recursive compiler macro expansion of ~A" name))
            (when (editor-expansion-captures-function-p next) (return form))
            (setq form next)))))))

(defun editor-static-definition-p (form operator)
  (and (el-guest-form-p form operator)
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

(defun editor-library-property-p (form)
  (and (or (el-guest-form-p form "define-symbol-prop")
           (el-guest-form-p form "function-put"))
       (= (el-list-length form) 4)
       (el-literal-form-p (second form)) (el-literal-form-p (third form))
       (or (el-literal-form-p (fourth form)) (el-guest-form-p (fourth form) "function")
           (el-guest-form-p (fourth form) "lambda"))))

(defun editor-note-library-form (form)
  ;; See the top-level handlers in bytecomp.el. Register macro definitions
  ;; and their properties, without evaluating unrelated initializers.
  (and (consp form)
       (cond
         ((el-guest-form-p form "require") :run)
         ((el-guest-form-p form "defmacro") :macro)
         ((editor-static-definition-p form "custom-declare-variable")
          ;; Defcustom expands to this call. Later LETs in this file
          ;; need dynamic binding before the option is initialized at load.
          (pushnew (second (second form)) *el-local-specials*)
          nil)
         ((editor-static-definition-p form "defalias")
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
         ((editor-library-property-p form) :property))))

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
  ;; It is bound when loading the compiled file.
  (el-hir-unit nil
    (lambda ()
      (let ((entry (funcall emit)))
        ;; Install the workers alongside the initializer. This also covers
        ;; libraries whose Lisp definitions are never run on this host.
        (loop for (name . code) in *editor-ccl-programs*
              do (el-hir-install-ccl name code))
        (el-hir-call 'vector-push-extend entry
                     (el-hir-call 'symbol-value (el-hir-constant '*editor-library-entries*)))))
    nil))

(defun editor-closed-library-entry-p (pair)
  ;; QUEUE-NATIVE-FILE-ENTRY stores (literal-vector root functions...).
  ;; Only the registration of a single closed child can be shared.
  (let ((root (second pair)) (child (third pair)))
    (and child (eq (miricl-compiler::hir-function-parent child) root)
         (null (miricl-compiler::hir-function-captures child))
         (loop for other in (cdddr pair)
               never (eq (miricl-compiler::hir-function-parent other) root)))))

(defun editor-library-registration-unit (pairs)
  ;; Compile-time actions have finished using the original units. Drop
  ;; just their private registration roots. Each child keeps its nested
  ;; functions, source sites and literal bank. EMIT-NATIVE-FILE-ENTRIES
  ;; replaces the reserved vectors in place with native descriptors.
  (let ((entries (make-array (length pairs))) (*el-current-range* nil))
    (loop for pair in pairs for i from 0 do
      (setf (svref entries i) (car pair)
            (miricl-compiler::hir-function-parent (third pair)) nil
            (cdr pair) (cddr pair)))
    (el-hir-unit nil
      (lambda () (el-hir-call 'editor-register-library-entries (el-hir-constant entries)))
      nil)))

(defun editor-menu-callbacks (kind value)
  ;; Follow only menu and submenu positions. Properties like :selected
  ;; and :help can themselves hold expressions, vectors or whole lists.
  (when (eq kind :callback) (return-from editor-menu-callbacks (list value)))
  (let ((work (list (if (eq kind :items) (cons "" value) value)))
        (seen (make-hash-table :test 'eq)) (bodies (make-hash-table :test 'eq)) callbacks)
    (loop while work for item = (pop work) unless (gethash item seen) do
      (setf (gethash item seen) t)
      (cond ((and (el-vector-p item) (>= (length item) 2) (el-string-p (aref item 0))
                  (if (= (length item) 3)
                      (not (el-keyword-p (aref item 2)))
                      (and (evenp (length item))
                           (loop for index from 2 below (length item) by 2
                                 always (el-keyword-p (aref item index))))))
             (let ((body (aref item 1)))
               (when (and (consp body) (not (gethash body bodies)))
                 (setf (gethash body bodies) t)
                 (push body callbacks))))
            ((and (consp item) (el-string-p (car item)) (el-constructor-length item)
                  (not (el-keymap-list-p (cdr item))))
             (let ((tail (cdr item)))
               ;; An unknown leading item might be a keyword. Its value
               ;; can never be assumed to be a command.
               (loop while (and (cdr tail) (or (eq (car tail) :unknown) (el-keyword-p (car tail))))
                     do (setq tail (cddr tail)))
               (dolist (child tail) (push child work))))))
    callbacks))

(defun editor-command-nodes (body &optional expression)
  ;; Check syntax before emitting anything. Never expand a callback
  ;; macro during file compilation. Quoted payloads remain opaque.
  (unless (and (consp body) (el-constructor-length body)
               (not (or (el-guest-form-p body "lambda") (el-guest-form-p body "autoload")
                        (el-keymap-list-p body)))
               (or expression (some #'consp (cdr body))
                   (and (el-guest-form-p body "setq")
                        (not (and (= (length body) 3) (el-self-evaluating-p (third body)))))
                   (el-guest-form-p body "if") (el-guest-form-p body "progn")
                   (el-guest-form-p body "and") (el-guest-form-p body "or")))
    (return-from editor-command-nodes nil))
  (let ((work (list body)) (seen (make-hash-table :test 'eq)) nodes saved)
    (catch 'el-decline-constructor
      (loop while work for form = (pop work) do
        (when (el-symbol-with-pos-p form) (return-from editor-command-nodes nil))
        (when (consp form)
          (unless (and (symbolp (car form)) (el-constructor-length form))
            (return-from editor-command-nodes nil))
          (el-constructor-visit form seen)
          (let* ((args (cdr form))
                 (op (cond ((el-guest-form-p form "quote") :quote)
                           ((el-guest-form-p form "function") :function)
                           (t (handler-case (el-operator (car form))
                                (elisp-error () (return-from editor-command-nodes nil)))))))
            (unless (case op
                      ((:quote :function) (and args (null (cdr args))
                                               (or (eq op :quote) (symbolp (first args)))))
                      (:if (cdr args))
                      (:setq (loop for tail on args by #'cddr
                                   always (and (cdr tail) (symbolp (car tail)))))
                      ((:progn :and :or nil) t))
              (return-from editor-command-nodes nil))
            (loop for tail on form do (push (vector tail (car tail) (cdr tail)) saved))
            (push (cons form op) nodes)
            (unless (member op '(:quote :function))
              (dolist (arg args) (push arg work))))))
      (values nodes saved))))

(defun editor-hir-eval-expansion (form source cells)
  ;; A backquoted face specification can construct a property list from
  ;; the current match data. Predict its shape without running a macro.
  ;; Only the expansion of the live macro can supply the actual operands.
  (let ((pattern (when (and (el-guest-form-p form "`") (eql (el-constructor-length form) 2))
                   (catch 'el-decline-constructor
                     (el-constructor-pattern (el-backquote (second form) 1) (make-hash-table :test 'eq))))))
    (if (consp pattern)
        (el-hir-call 'el-native-eval-expansion source cells
                     (el-hir-constant pattern) (el-hir-constructor-entry pattern))
        (el-hir-call 'el-native-eval-expansion source cells))))

(defun editor-hir-command (form op entries command)
  ;; Children are sibling native functions in this unit. Both a special
  ;; form and a replacement ordinary function can call the same operand,
  ;; without duplicating its code or walking syntax at command time.
  (let* ((args (cdr form)) (source (el-hir-constant form))
         (cells (unless command (el-hir-argument 0)))
         (env (if command (el-hir-constant '(t)) (el-hir-call 'el-eval-environment cells))))
    (labels ((variable (name &optional value)
               (let ((key (el-hir-constant name)))
                 (cond (cells (apply #'el-hir-call 'el-eval-variable key cells (when value (list value))))
                       (value (el-hir-call 'el-set key value))
                       (t (el-hir-call 'el-value key)))))
             (emit (arg)
               (cond ((consp arg)
                      (let ((binding (gethash arg entries)))
                        (el-hir-invoke (miricl-compiler::hir-read-variable (caar binding) binding)
                                       (when cells (list cells)))))
                     ((el-self-evaluating-p arg) (el-hir-constant arg))
                     (t (variable arg))))
             (sequence-value (forms)
               (let (last)
                 (dolist (arg forms (or last (el-hir-constant nil))) (setq last (emit arg)))))
             (expand () (if command (el-hir-call 'el-native-command-expansion source env)
                            (editor-hir-eval-expansion form source cells)))
             (special ()
               (case op
                 ((:quote :function) (el-hir-constant (first args)))
                 (:progn (sequence-value args))
                 (:if (el-hir-branch (emit (first args)) (lambda () (emit (second args)))
                                     (lambda () (sequence-value (cddr args)))))
                 (:setq
                  (let (last)
                    (loop for (name rhs) on args by #'cddr do
                      (setq last (variable name (emit rhs))))
                    (or last (el-hir-constant nil))))
                 ((:and :or)
                  (let* ((and-p (eq op :and)) (last (el-hir-constant and-p)))
                    (dolist (arg args last)
                      (flet ((more () (emit arg)) (done () last))
                        (setq last (if and-p (el-hir-branch last #'more #'done)
                                       (el-hir-branch last #'done #'more))))))))))
      (el-hir-with-bindings
       (lambda ()
         (unless (member op '(:quote :function))
           (miricl-compiler::hir-bind-value
            '*el-frames* (el-hir-call 'el-enter-form source env (el-hir-constant nil)) nil '(*el-frames*)))
         (let ((target (el-hir-call 'el-command-target (el-hir-constant (car form))
                                    (el-hir-constant (length args)))))
           (flet ((call ()
                    (el-hir-branch (el-hir-call 'functionp target)
                                   (lambda () (apply #'el-hir-call 'el-invoke-in-frame target
                                                     (mapcar #'emit args)))
                                   #'expand)))
             (cond ((not op) (call))
                   ((member op '(:quote :function))
                    (el-hir-branch (el-hir-call 'eq target (el-hir-constant op)) #'special #'expand))
                   (t (el-hir-branch (el-hir-call 'eq target (el-hir-constant op)) #'special #'call))))))))))

(defun editor-emit-expression (body &optional function consumer)
  ;; Menu callbacks are closed lexical commands. EVAL supplies the
  ;; validated cells of each invocation to the root and its children.
  (multiple-value-bind (nodes saved) (editor-command-nodes body (not function))
    (when nodes
      (let ((entries (make-hash-table :test 'eq)) (parameters (unless function (list (gensym)))))
        (loop for (form . op) in nodes
              for entry = (el-hir-closure nil parameters (lambda () (editor-hir-command form op entries function))
                                          (and function (eq form body)))
              do (cond ((not (eq form body))
                        (setf (gethash form entries)
                              (miricl-compiler::hir-bind-value (gensym) entry nil nil)))
                       (function
                        (el-hir-call 'el-register-command function (el-hir-constant consumer)
                                     (el-hir-constant body) entry (el-hir-constant saved)))
                       (t
                        (el-hir-call 'el-register-eval (el-hir-constant body) entry (el-hir-constant saved)))))
        t))))

(defun editor-emit-closed-expression (form lexical)
  ;; Compile for the dialect supplied by the library's EVAL call.
  ;; Keep the original edges for el-saved-form.
  (let* ((*el-lexical* lexical) (*el-local-specials* nil) (*el-inspect-source* t)
         (saved (loop for (node) in (el-open-syntax nil form nil) when (consp node)
                      collect (vector node (car node) (cdr node))))
         (expand *el-file-expander*) operators
         (*el-file-expander* (lambda (expr)
                              (when (symbolp (car expr)) (pushnew (car expr) operators))
                              (funcall expand expr)))
         (entry (el-hir-closure nil (list (gensym)) (lambda () (el-lower form nil)))))
    (el-hir-call 'el-register-closed-eval (el-hir-constant form) (el-hir-constant lexical) entry
                 (el-hir-constant saved) (el-hir-constant operators))))

(defun editor-dynamic-constructor (form)
  ;; A nullary maker returns a dynamically bound object after populating
  ;; it. Compile only the call structure. All literals (including nested
  ;; lambda expressions) come from the actual runtime construction.
  (when (and (el-guest-form-p form "lambda") (eql (el-constructor-length form) 3)
             (null (second form)))
    (let ((body (third form)))
      (when (and (el-guest-form-p body "let") (el-constructor-length body)
                 (eql (el-constructor-length (second body)) 1)
                 (eql (el-constructor-length (car (second body))) 2))
        (destructuring-bind (name value) (car (second body))
          ;; The file codec can share a trailing argument list across
          ;; distinct calls. Check each expression separately.
          (catch 'el-decline-constructor
            (flet ((pattern (x)
                     (or (el-constructor-pattern x (make-hash-table :test 'eq))
                         (throw 'el-decline-constructor nil))))
              (list* (car body) :let (list :initializer (el-writable-symbol name) (pattern value))
                     (mapcar #'pattern (cddr body))))))))))

(defun editor-emit-language-inits (inits)
  ;; CC Mode records its initializers with c-lang-defvar. Plain
  ;; c-lang-const expands to a literal call, already native in EVAL.
  (el-list-length inits)
  (dolist (init (cdr inits))
    (el-list-length init)
    (let ((body (second init)))
      (when (and (consp body) (not (el-literal-form-p body))
                 (not (el-guest-form-p body "c-lang-const")))
        (editor-emit-closed-expression body nil))))
  ;; The syntax-table makers are constructed lazily. Get their shapes
  ;; from the same language definitions and share them across modes.
  (let ((prefix (el-intern "c-mode-prefix")) modes patterns)
    (maphash (lambda (mode plist) (when (el-plist-get plist prefix) (push mode modes))) *el-plists*)
    (dolist (mode modes)
      (dolist (name '("c-make-mode-syntax-table" "c-make-no-parens-syntax-table"))
        (let ((fn (el-funcall (el-intern "c-get-lang-constant") (el-intern name) nil mode)))
          (when fn
            (pushnew (or (editor-dynamic-constructor fn)
                         (error "Cannot compile ~A for ~A" name mode))
                     patterns :test #'equal)))))
    (dolist (pattern patterns)
      (el-hir-call 'el-register-dynamic-constructor (el-hir-constant pattern)
                   (el-hir-constructor-entry pattern)))))

(defun editor-emit-highlights (initializer)
  ;; Font Lock evaluates each subexpression's face with (eval FACE t).
  ;; Backquote can mix computed matchers with quoted highlight data.
  (let ((items (catch 'el-decline-constructor
                 (el-constructor-shape initializer (make-hash-table :test 'eq)))))
    (el-list-length items)
    (dolist (item items)
      (when (consp item)
        (el-list-length item)
        (dolist (match (cdr item))
          (when (and (consp match) (integerp (car match)) (consp (cdr match)))
            (let ((face (second match)))
              (when (and (consp face) (not (el-literal-form-p face))
                         (not (editor-emit-expression face)))
                ;; A face can contain bindings and control forms, such as
                ;; Diff's save-match-data around a second search.
                (editor-emit-closed-expression face t)))))))))

(defun editor-form-expander (form)
  (if (and (el-guest-form-p form "defvar")
           (member (second form) '("grep-mode-font-lock-keywords" "diff-font-lock-keywords")
                   :key #'el-intern))
      ;; GNU backquote constructs fresh literal lists. Capture the ones
      ;; actually lowered into the initializer, without expanding it twice.
      (lambda (expr)
        (let ((expanded (editor-expand-library-form expr)))
          (when (eq expr (third form)) (editor-emit-highlights expanded))
          expanded))
      #'editor-expand-library-form))

(defun editor-emit-option-forms (form)
  ;; Calendar and Todo map EVAL over the selected date format. Grep
  ;; evaluates the cdr of each substitution with explicit bindings.
  (when (and (el-guest-form-p form "defconst")
             (eq (second form) (el-intern "c-lang-variable-inits"))
             (equal (third form) (list (el-intern "cc-eval-when-compile") (second form))))
    (editor-emit-language-inits (el-value (second form))))
  (let ((kind (cond ((and (el-guest-form-p form "defcustom")
                          (member (second form) '("calendar-american-date-display-form"
                                                  "calendar-european-date-display-form"
                                                  "calendar-iso-date-display-form")
                                  :key #'el-intern)) :forms)
                    ((and (el-guest-form-p form "defconst")
                          (eq (second form) (el-intern "grep-expand-keywords"))) :alist))))
    (when (and kind
               (el-guest-form-p (third form) "quote") (eql (el-constructor-length (third form)) 2))
      (flet ((emit (body)
               (when (and (consp body) (not (editor-emit-expression body)))
                 (error "Cannot compile expression ~S in ~A" body (second form)))))
        (let ((forms (second (third form))))
          (el-list-length forms)
          (dolist (item forms)
            (ecase kind
              (:forms (emit item))
              (:alist (unless (consp item) (el-wrong-type "consp" item)) (emit (cdr item))))))))))

(defun editor-eval-pattern (operand)
  ;; SRecode and Semantic construct SETQ-MODE-LOCAL with a computed
  ;; mode. Predict the single-assignment expansion in mode-local.el
  ;; without running a macro. The live expansion supplies every literal
  ;; and the temporary captured by the file-buffer callback.
  (when (and (el-guest-form-p operand "`") (eql (el-constructor-length operand) 2)
             (el-guest-form-p (second operand) "setq-mode-local")
             (eql (el-constructor-length (second operand)) 4))
    (flet ((call (name &rest args) (list* (el-intern name) nil args)))
      (list (el-intern "let*") :let* :lexical
            (call "mode-local-bind" (call "list" (call "cons" :literal :reference))
                  :literal :literal)
            (call "mode-local-map-mode-buffers"
                  (list (el-intern "lambda") :lambda nil
                        (call "set" (call "make-local-variable" :literal) :reference))
                  :literal)
            :reference))))

(defun editor-emit-commands (consumer function operands)
  (destructuring-bind (name kind position min max) consumer
    (when (and (<= min (length operands) max)
               (or (not (eq kind :callback)) (null (cdr operands))
                   (multiple-value-bind (noexp known) (miricl-compiler::hir-primary-constant (second operands))
                     (and known (not noexp)))))
      (let ((value (el-file-list-value (nth (1- position) operands))))
        (when (and value (or (not (eq kind :menu)) (consp value)))
          (dolist (body (editor-menu-callbacks kind value))
            (editor-emit-expression body function name)))))))

(defun editor-prepare-generic-compilation (path)
  ;; GNU's eval-when-compile macro calls these helpers while emitting
  ;; cl-generic itself. Only the detached compiler needs them. Use
  ;; miriel's CLOS methods to answer the macro's generalizer queries.
  (let ((*el-evaluation-mode* :native) (*el-deferred-functions* (list nil))
        (name (el-intern "cl-generic-generalizers")))
    (el-library-definitions
     path '("cl--generic-dispatchers" "cl--generic-compiler" "cl--generic-get-dispatcher"
            "cl--generic-head-used" "cl--generic-head-generalizer"
            "cl--generic-type-specializers" "cl--generic-typeof-generalizer"
            "cl--generic-derived-mode-specializers" "cl--generic-derived-mode-generalizer"
            "cl--generic-oclosure-tag" "cl--generic-oclosure-generalizer")
     '("cl-generic-define-generalizer"))
    (el-library-section path '("cl-generic-generalizers")
      (lambda (form)
        (and (or (el-guest-form-p form "cl-defgeneric") (el-guest-form-p form "cl-defmethod"))
             (eq (second form) name))))
    (el-finish-definitions)))

(defun editor-compile-library (path output)
  (when (equal path (editor-expand "emacs-lisp/cl-generic.el" *editor-root*))
    (editor-prepare-generic-compilation path))
  (multiple-value-bind (source codes) (el-read-library path)
    (unless source (error "Missing source for ~A" path))
    (let* ((*el-source-codes* (and codes (cons source codes)))
           (*el-evaluation-mode* :native) (*el-deferred-functions* nil)
           (*el-compiling-library* t) (*el-loading* (cons path *el-loading*))
           (*el-file-commands* #'editor-emit-commands)
           (*el-file-eval-pattern* #'editor-eval-pattern)
           (*editor-library-macros* nil) (*editor-eval-and-compile* nil)
           (*el-plist-overrides* (make-hash-table :test 'eq))
           (variables (el-intern "byte-compile-bound-variables"))
           (lexical (source-lexical-p source nil))
           (shorthands (el-file-shorthands source))
           (records (make-array 32 :adjustable t :fill-pointer 0))
           (seen (make-hash-table :test 'eq))
           (batch (list nil (make-hash-table) (make-hash-table :test 'eq)))
           (roots nil) (pending nil)
           (miricl-compiler::*location-dictionary* (make-hash-table :test 'equal)))
      ;; Use the same literal graph and ordered native emission as COMPILE-FILE.
      ;; Resolve the file compiler's private bootstrap symbols in this VM.
      (flet ((file-symbol (name) (miricl-compiler::compiler-primitive 10 1 name)))
        (let ((dump (file-symbol "%FASL-DUMP")))
          (progv (mapcar #'file-symbol '("%FASL-RECORDS" "%FASL-SEEN" "%FILE-COLLECT-OBJECT-REFERENCES"))
              (list records seen nil)
            (labels ((reserve (unit)
                       (let* ((entry (miricl-compiler::queue-native-file-entry batch unit nil nil))
                              (pair (caar batch)))
                         (unless entry (error "Cannot compile native initializer for ~A" path))
                         (values (editor-dump-library-entry entry batch records seen dump) pair)))
                     (flush ()
                       (when pending
                         (push (if (cdr pending)
                                   (reserve (editor-library-registration-unit (nreverse pending)))
                                   (gethash (caar pending) seen))
                               roots)
                         (setq pending nil)))
                     (queue (unit)
                       ;; Registration may follow reconstruction of passive
                       ;; literals only. Keep CCL installs, nested factories
                       ;; and executable recipes at their original positions.
                       (let ((start (length records)))
                         (multiple-value-bind (id pair) (reserve unit)
                           (if (and (null *editor-ccl-programs*) (eq (caar batch) pair)
                                    (editor-closed-library-entry-p pair)
                                    (editor-elw-data-p records start))
                               (push pair pending)
                               (progn (flush) (push id roots))))))
                     (emit (form)
                       ;; Macros such as define-compilation-mode look up
                       ;; earlier file declarations before their initializers
                       ;; run. Keep this snapshot separate from local DEFVARs
                       ;; in the current form and from the compiler's own list.
                       (progv (list variables)
                           (list (el-binding-value variables (copy-list *el-local-specials*)))
                         (emit-form form)))
                     (emit-form (form)
                       (let* ((*editor-ccl-programs* nil)
                              (*el-current-range* (el-form-range form))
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
                            (when (editor-static-definition-p expanded "defalias")
                              (setq expanded (editor-library-defalias expanded)))
                            (let ((unit
                                    (editor-library-unit
                                     (lambda ()
                                       (el-hir-closure nil nil
                                         (lambda ()
                                           (let ((*el-library-initializer* miricl-compiler::*hir-function*)
                                                 (*el-literal-initializer*
                                                   (and (or *editor-eval-and-compile*
                                                            (editor-library-property-p expanded))
                                                        miricl-compiler::*hir-function*))
                                                 (*el-file-expander* (editor-form-expander form)))
                                             (editor-emit-option-forms form)
                                             (el-hir-at-source expanded nil
                                               (lambda () (el-lower-expanded expanded nil))))))))))
                              ;; Freeze literals before executing compile-time effects.
                              (queue unit)
                              (let ((action (editor-note-library-form expanded)))
                                (when (or *editor-eval-and-compile* action)
                                  (editor-run-library-form unit action expanded)))))))
                       ;; EVAL-SOURCE owns the reader, dialect and source ranges.
                       nil))
              (push (reserve (editor-library-unit (lambda () (el-hir-constant (list path lexical shorthands)))))
                    roots)
              (let ((names (el-intern "read-symbol-shorthands")))
                (progv (cons names (mapcar #'el-intern '("current-load-list" "load-file-name"
                                                        "load-in-progress" "noninteractive")))
                    (list (el-binding-value names shorthands) (list path) path t t)
                  (eval-source source :mode :native :file path :lexical lexical :include #'emit)))
              (flush)
              (setq roots (nreverse roots))
              (miricl-compiler::emit-native-file-entries batch roots)
              (miricl-compiler::write-compact-file output roots (coerce records 'simple-vector))))))))
  (values))
(in-package #:cl-user)
(values)
