;;;; Elisp expansion, binding and control flow. EVAL shares the HIR builder
;;;; and can also use existing native code for literals and simple calls.
(in-package #:miriel)

(defvar *el-evaluation-mode* :hir)
(defvar *el-lexical* nil)
(defvar *el-local-specials* nil)
(def-el "internal-make-var-non-special" (symbol)
  ;; startup.el uses this for argument-processing variables like argv.
  (setq symbol (el-check-symbol symbol))
  (if (el-constant-symbol-p symbol)
      (setf (gethash symbol *el-specials*) nil)
      (remhash symbol *el-specials*))
  (setq *el-local-specials* (remove symbol *el-local-specials*))
  nil)
(defvar *el-eval-bindings* nil)
(defvar *el-open-bindings* nil)
(defvar *el-outer-accessors* nil)
(defvar *el-open-factories* nil)
(defvar *el-lowering-path* nil)
(defvar *el-definitions* (make-hash-table :test 'equal))
(defvar *el-catch-targets* nil)
(defvar *el-deferred-functions* nil)
(defvar *el-deferred-template* nil)
(defvar *el-compiling-library* nil)
(defvar *el-library-initializer* nil)
(defvar *el-literal-initializer* nil)
(defvar *el-file-expander* nil)
(defvar *el-file-factories* nil)
(defvar *el-inspect-source* nil)
(defvar *el-source-context* nil)
(defvar *el-eval-factory* nil)
(defvar *el-file-eval-pattern* nil)
(defvar *el-constructor-lambda* nil)
(defvar *el-command-consumers* nil)
(defvar *el-file-commands* nil)
(defvar *el-file-lists* nil)
(defvar *el-command-entries* nil)
(defvar *el-eval-entries* nil)
(defvar *el-dynamic-eval-entries* nil)
(defvar *el-lexical-eval-entries* nil)
(defvar *el-dynamic-constructors* nil)
(defvar *el-interactive-readers* nil)

(defun el-arity (form minimum &optional maximum)
  (let ((n (el-list-length (cdr form))))
    (unless (and (>= n minimum) (or (null maximum) (<= n maximum)))
      (el-signal "wrong-number-of-arguments" (list (car form) n)))
    n))

(defun el-guest-form-p (form name)
  (and (consp form) (el-eq (car form) (el-intern name))))

(defun el-quote (value) (list (el-intern "quote") value))

(defun el-backquote (value depth &optional path)
  ;; Preserve nested commas. A splice contributes a whole segment of a list,
  ;; while a dotted comma supplies the last argument to append.
  (let ((vectorp (and (vectorp value) (not (el-string-p value)) (not (bit-vector-p value)))))
    (when (or (consp value) vectorp)
      (when (member value path :test #'eq) (el-signal "circular-list" (list value)))
      (push value path))
    (cond
      ((and (atom value) (not vectorp)) (el-quote value))
      ((or (el-guest-form-p value ",") (el-guest-form-p value ",@")
           (el-guest-form-p value "`"))
       (el-arity value 1 1)
       (let ((level (if (el-guest-form-p value "`") (1+ depth) (1- depth))))
         (if (zerop level)
             (second value)
             (list (el-intern "list") (el-quote (car value))
                   (el-backquote (second value) level path)))))
      (t
       (let ((tail (if vectorp (coerce value 'list) value))
             (seen nil) (parts nil) (items nil))
         (flet ((flush ()
                  (when items (push (cons (el-intern "list") (nreverse items)) parts)
                        (setq items nil))))
           (loop while (and (consp tail) (not (el-guest-form-p tail ","))
                            (not (el-guest-form-p tail "`"))) do
             (when (member tail seen) (el-signal "circular-list" (list value)))
             (push tail seen)
             (let ((element (pop tail)))
               (if (and (= depth 1) (el-guest-form-p element ",@"))
                   (progn (el-arity element 1 1) (flush) (push (second element) parts))
                   (push (el-backquote element depth path) items))))
           (flush)
           (when tail (push (el-backquote tail depth path) parts))
           (cond (vectorp (cons (el-intern "vconcat") (nreverse parts)))
                 ((null (cdr parts)) (car parts))
                 (t (cons (el-intern "append") (nreverse parts))))))))))

(defun el-expand-once (form environment &optional lowering)
  (when (and (consp form) (or (el-symbol-p (car form)) (el-special-form-p (car form))))
    (let* ((entry (assoc (car form) environment :test #'el-eq))
           (function (if entry (cdr entry) (el-macro (car form)))))
      (cond
        (function
         (el-list-length form)
         ;; EVAL's dialect applies during macro expansion only. Explicit
         ;; macroexpand calls and execution of the expansion see the
         ;; caller's lexical-binding. Copy declarations for eval-and-compile
         ;; so macros cannot mutate the compiler's list.
         (return-from el-expand-once
           (values
            (if lowering
                (let ((vars (el-intern "macroexp--dynvars"))
                      (dialect (el-intern-literal "lexical-binding")))
                  (progv (list vars dialect)
                      (list (el-binding-value vars (copy-list *el-local-specials*))
                            (el-binding-value dialect *el-lexical*))
                    (apply #'el-funcall function (cdr form))))
                (apply #'el-funcall function (cdr form)))
            t)))
        ((and (not entry) (el-guest-form-p form "`"))
         (el-arity form 1 1)
         (return-from el-expand-once (values (el-backquote (second form) 1) t))))))
  (values form nil))

(defun el-check-macro-environment (environment)
  (el-list-length environment)
  (dolist (entry environment)
    (unless (and (consp entry) (el-symbol-p (car entry)))
      (el-error "Expected a macro binding, got ~S" entry))))

(defun el-macroexpand-1 (form &optional environment)
  (el-check-macro-environment environment)
  (values (el-expand-once form environment)))

(defun el-macroexpand (form &optional environment lowering)
  (el-check-macro-environment environment)
  (let ((seen nil) (environment (copy-list environment)))
    (loop
      (multiple-value-bind (next expanded) (el-expand-once form environment lowering)
        (unless expanded (return form))
        (push form seen)
        (when (member next seen :test #'el-equal) (el-error "Recursive expansion of ~A" (car form)))
        (setq form next)))))

(defun el-catch (tag thunk)
  (let* ((token (gensym)) (*el-catch-targets* (acons tag token *el-catch-targets*)))
    (catch token (funcall thunk))))

(defun el-throw (tag value)
  (let ((target (and tag (assoc tag *el-catch-targets* :test #'el-eq))))
    (unless target (el-signal "no-catch" (list tag value)))
    (throw (cdr target) value)))

(defun el-condition-match-p (condition names)
  (let ((symbol (el-error-symbol condition)))
    (some (lambda (name) (or (el-eq name t) (el-condition-p symbol name))) names)))

(def-el "handler-bind-1" (body &rest handlers)
  ;; The upstream handler-bind macro evaluates all its handlers before
  ;; calling this primitive. A normal handler return declines the signal.
  (loop for (names . rest) on handlers by #'cddr do
    (unless rest (el-error "Missing handler for ~A" (print-elisp names)))
    (el-list-length names)
    (mapc #'el-check-symbol names))
  (handler-bind
      ((elisp-error
         (lambda (condition)
           (loop for (names handler) on handlers by #'cddr do
             (when (el-condition-match-p condition names)
               ;; Debuggers use the handler itself as the backtrace base,
               ;; including anonymous closures without an entry wrapper.
               (el-evaluated-call handler (el-function handler)
                                  (list (el-error-descriptor condition))
                                  (el-frame-caller *el-frames*)))))))
    (el-funcall body)))

(defun el-handle (body success &rest handlers)
  ;; Unmatched errors must reach an outer handler-bind with the current
  ;; dynamic bindings and cleanups still active. Successful matches unwind
  ;; before invoking their handler, as does a :success clause.
  (multiple-value-bind (handler value)
      (block select
        (handler-bind
            ((elisp-error
               (lambda (condition)
                 (loop for (names fn) on handlers by #'cddr do
                   (when (el-condition-match-p condition names)
                     (return-from select (values fn (el-error-descriptor condition))))))))
          (values success (funcall body))))
    (if handler (funcall handler value) value)))

(defun el-frame-binding (name value special &optional pending)
  ;; A lambda reached via FUNCALL or as a callback already has a frame
  ;; from its entry wrapper. Allocate inspection state only as needed.
  (let* ((state (el-frame-state *el-frames*))
         (binding (cons name (if special (el-binding-cell name value t pending) value))))
    (when state (push binding (el-live-frame-bindings state)))
    (if special (cdr binding) binding)))

(defun el-expose-binding (sym table value)
  ;; The old binding has already been popped. Its last value remains
  ;; visible until the watcher permits restoration, including if it
  ;; exits nonlocally. Do not validate this value a second time.
  (let ((outer (and (boundp sym) (el-dynamic-cell sym table))))
    (cond ((el-local-binding-p outer) (setf (el-local-binding-value outer) value))
          (table (setf (gethash sym table) value))
          ((eq value *el-void*) (remhash sym *el-globals*))
          (t (setf (gethash sym *el-globals*) value)))))

(defun el-check-saved-binding (sym table saved cell)
  ;; A valid, unwatched restore should never publish a thread's private
  ;; binding to another thread. Only a failed check leaves it in place.
  (handler-bind
      ((elisp-error
         (lambda (condition)
           (declare (ignore condition))
           (el-expose-binding sym table (el-local-binding-value cell)))))
    (let ((value (el-forwarded-value sym saved)))
      (when table (el-checked-buffer-value sym value))
      (unless (eq value saved) (el-expose-binding sym table value)))))

(defun el-unlet (sym cell buffer)
  ;; Removal or buffer death cancels a local restoration. A recreated
  ;; local still gets the original saved value, as in GNU do_one_unbind.
  (let* ((slot (el-local-binding-table cell))
         (removed (consp slot))
         (table (if removed (car slot) slot))
         (where (and table buffer))
         (saved (and removed (cdr slot))))
    (when (and table
               (or (not (nth-value 1 (gethash sym table)))
                   (not (or (eq where *el-buffer*) (el-funcall (el-intern "buffer-live-p") where)))))
      (return-from el-unlet nil))
    (unless removed
      ;; A toplevel setter or debugger could have updated this value.
      (setq saved (let ((*el-locals* table)) (el-cell sym)))
      (unless (el-active-watchers sym)
        (return-from el-unlet (el-check-saved-binding sym table saved cell)))
      (el-expose-binding sym table (el-local-binding-value cell)))
    (let ((default (and (not table) (or (get sym 'el-forwarded) (el-localized-variable-p sym))))
          (value (unless (eq saved *el-void*) saved)))
      ;; A forwarded global restores via SET-DEFAULT and then UNLET.
      ;; Each operation uses the watchers still installed at that time.
      (when default (el-notify-variable sym value "set"))
      (unless (and default (el-localized-variable-p (el-variable-target sym)))
        (el-notify-variable (el-variable-target sym) value "unlet" where))
      (let* ((target (el-variable-target sym))
             (*el-locals* (unless default (or table *el-locals*))))
        (unless (el-local-p target) (setq *el-locals* nil))
        (if (and (eq saved *el-void*) (null *el-locals*) (not (el-default-let-p target)))
            (remhash target *el-globals*)
            (el-store-variable target saved))))))

(defun el-pop-frame-binding (cell)
  ;; A parallel LET drops its lexical environment first. LET* keeps all
  ;; lexical pairs until the first lexical binding is unwound.
  (let* ((state (caar *el-frames*))
         (all (and state (el-live-frame-bindings state)))
         (tail (member cell all :key #'cdr)))
    (when tail
      (setf (el-live-frame-bindings state)
            (if (or (eq tail all)
                    (loop for binding in (cdr tail)
                          always (el-local-binding-p (cdr binding))))
                (cdr tail)
                (delete cell all :key #'cdr :count 1))))))

(defun el-checked-local-p (sym)
  (let ((kind (gethash sym *el-automatic-locals*)))
    (and (keywordp kind) (not (eq kind :any)))))

(defun el-restore-bindings (names cells inspect buffer)
  ;; PROGV has already popped the complete group. No guest callbacks run
  ;; for ordinary unobserved values. Only an observable restore needs the
  ;; preceding bindings back, with their original mutable cells. Protect
  ;; that prefix too, since even an UNLET watcher may throw or signal.
  (loop while names for sym = (pop names) for cell = (pop cells)
        for table = (el-local-binding-table cell) do
    (when inspect (el-pop-frame-binding cell))
    (when (or (el-active-watchers sym)
              (member (get sym 'el-forwarded) '(:boolean :integer))
              (and table (or (consp table) (el-checked-local-p sym))))
      (if names
          (return (unwind-protect
                      (progv names cells (el-unlet sym cell buffer))
                    (el-restore-bindings names cells inspect buffer)))
          (el-unlet sym cell buffer)))))

(defun el-binding-pending-p (sym)
  ;; Reserve the outgoing value before any callback or field check.
  ;; Even a type error can install a watcher through a signal handler.
  (or (el-active-watchers sym)
      (eq (get sym 'el-forwarded) :integer)
      (and (el-local-p sym) (el-checked-local-p sym))))

(defun el-enter-binding (sym value table buffer)
  ;; An inherited field uses SET-DEFAULT. Otherwise the watcher may
  ;; switch buffers before the store, without moving the saved binding.
  (let ((field (and (not table) (el-buffer-field-p sym))))
    (el-notify-variable sym value (if field "set" "let")
                        (and (not field) (or table (gethash sym *el-automatic-locals*)) buffer))
    (let ((*el-locals* (and (not field) (el-local-p sym) *el-locals*)))
      (el-store-variable sym value))))

(defun el-bind-variables (names values body inspect)
  ;; A singleton list requests just a positioned lexical name check.
  (loop while (consp (car names)) do (el-check-symbol (car (pop names))))
  (unless names (return-from el-bind-variables (funcall body)))
  (let* ((sym (el-writable-symbol (el-variable-target (pop names))))
         (value (pop values))
         (pending (el-binding-pending-p sym))
         (initial (if pending (el-cell sym) value))
         (cell (if inspect (el-frame-binding sym initial t pending)
                   (el-binding-value sym initial t pending)))
         (buffer (when *el-locals* *el-buffer*))
         (targets (list sym)) (cells (list cell)))
    ;; One PROGV and one cleanup for a run of independent, unchecked
    ;; bindings. Keep the lists in unwind order. Stop before a name
    ;; which can signal, observe, alias or shadow an earlier binding.
    (unless pending
      (loop while names for next = (car names)
            while (and (symbolp next) (not (gethash next *el-aliases*))
                       (not (member next *el-constants*)) (not (member next targets))
                       (not (el-binding-pending-p next))) do
        (push (pop names) targets)
        (push (if inspect (el-frame-binding next (pop values) t)
                  (el-binding-value next (pop values) t))
              cells)))
    ;; Binding inhibit-quit to nil can release a pending quit, as can
    ;; leaving a scope that inhibited it. Finish restoration first.
    (let* ((flag (loop for target in targets for binding in cells
                       when (eq target (el-intern-literal "quit-flag")) return binding))
           (check (or flag (member (el-intern-literal "inhibit-quit") targets))))
      (unwind-protect
           (progv targets cells
             (when pending (el-enter-binding sym value (el-local-binding-table cell) buffer))
             (when check (el-check-quit))
             (if names (el-bind-variables names values body inspect) (funcall body)))
        (el-restore-bindings targets cells inspect buffer)
        (when check (el-check-quit (and flag (el-local-binding-value flag))))))))

(defun el-bind-inspected-let (names values body)
  ;; GNU publishes a parallel LET's lexical environment only after
  ;; all the dynamic bindings, including their watchers, have run.
  (let* ((state (el-frame-state *el-frames*))
         (lexical (and state (el-live-frame-bindings state))))
    (if lexical
        (progn
          (setf (el-live-frame-bindings state) nil)
          (el-bind-variables names values
            (lambda ()
              (setf (el-live-frame-bindings state)
                    (nconc lexical (el-live-frame-bindings state)))
              (funcall body)) t))
        (el-bind-variables names values body t))))

(defun el-hir-frame-environment (environment)
  ;; Share the same list tail between nested calls. Each lexical binding
  ;; extends it once, using the cell that SETQ and closures already use.
  (cond ((not *el-lexical*) (el-hir-constant nil))
        ((assoc '%el-frame-environment environment)
         (miricl-compiler::hir-read-variable '%el-frame-environment environment))
        (*el-eval-bindings*
         (el-hir-call 'el-reflect-environment (el-hir-open-environment environment)))
        (t (el-hir-constant '(t)))))

(defun el-hir-name (name)
  ;; A positioned name can change its status between lowering and use.
  ;; Validate after evaluating a binding initializer or SETQ value.
  (if (or (symbolp name) (not (el-symbol-with-pos-p name))) name
      (progn
        (el-hir-call 'el-check-symbol (el-hir-constant name))
        (el-bare-symbol name))))

(defun el-dynamic-name-p (name kind)
  ;; GNU funcall_lambda binds every parameter of a lexical closure
  ;; lexically. Special declarations still govern LETs in the body.
  (or (not *el-lexical*)
      (and (not (eq kind :parameter))
           (or (member name *el-local-specials*) (el-special-p name)))))

(defun el-hir-bind-lexical (name value environment &optional open)
  (let* ((stored (cond (*el-inspect-source*
                        (el-hir-call 'el-frame-binding (el-hir-constant name) value
                                     (el-hir-constant nil)))
                       (open (el-hir-call 'cons (el-hir-constant name) value))
                       (t value)))
         (local (miricl-compiler::hir-bind-value name stored environment nil)))
    (when (or open *el-inspect-source*)
      (push (car local) *el-open-bindings*)
      (when *el-inspect-source*
        (setq local
              (miricl-compiler::hir-bind-value
               '%el-frame-environment
               (el-hir-call 'cons stored (el-hir-frame-environment environment)) local nil))))
    local))

(defun el-plain-binding (name value)
  ;; Alias targets may change after compilation. Leave aliases and
  ;; bindings that need entry actions to EL-BIND-VARIABLES.
  (unless (or (gethash name *el-aliases*) (el-quit-control-p name)
              (el-binding-pending-p name))
    (let ((cell (el-binding-value (el-writable-symbol name) value t))
          (buffer (when *el-locals* *el-buffer*)))
      ;; A watcher can appear while the body runs.
      (cons cell (lambda () (el-restore-bindings (list name) (list cell) nil buffer))))))

(defun el-hir-unwind-protect (body cleanup)
  (miricl-compiler::hir-single
   (miricl-compiler::hir-emit :control-call
     (list miricl-compiler::*hir-dynamic* body (el-hir-constant nil) cleanup)
     :multiple '(3) :call)))

(defun el-hir-bind-one (name value body)
  ;; A known dynamic name can bind its cell directly. Avoid retaining
  ;; the general binder and PROGV on every recursive macro expansion.
  (let ((scope (el-hir-call 'el-plain-binding (el-hir-constant name) value)))
    (el-hir-branch scope
      (lambda ()
        (let* ((cell (el-hir-call 'car scope))
               (local (miricl-compiler::hir-bind-value '%el-cell cell nil nil))
               (env (miricl-compiler::hir-bind-value '%el-body body local nil)))
          (flet ((invoke ()
                   (el-hir-with-bindings
                    (lambda ()
                      (miricl-compiler::hir-bind-value
                       name (miricl-compiler::hir-read-variable '%el-cell env) nil (list name))
                      (el-hir-invoke (miricl-compiler::hir-read-variable '%el-body env) nil)))))
            (el-hir-unwind-protect (el-hir-closure nil nil #'invoke) (el-hir-call 'cdr scope)))))
      (lambda ()
        (el-hir-call 'el-bind-variables (el-hir-constant (list name))
                     (el-hir-call 'list value) body (el-hir-constant nil))))))

(defun el-hir-bind-variables (pairs environment emit &optional kind)
  ;; Initializers and arguments belong to the parent HIR function.
  ;; Only a dynamic extent needs a body closure. Local DEFVAR leaves
  ;; an existing lexical binding visible to direct reads.
  (let (names values)
    (dolist (pair pairs)
      ;; Earlier dynamic bindings may change symbols-with-pos-enabled.
      ;; Validate later occurrences at their own binding step.
      (let* ((raw (car pair))
             (later (and names (el-symbol-with-pos-p raw)))
             (name (el-writable-symbol (if later (el-bare-symbol raw) (el-hir-name raw)))))
        (if (el-dynamic-name-p name kind)
            (progn
              ;; A local DEFVAR can change a LET inside otherwise identical
              ;; source lambdas without adding a captured lexical cell.
              (when (and *el-source-context* *el-lexical*) (push name (car *el-source-context*)))
              (push (if later raw name) names)
              (push (cdr pair) values))
            (progn
              (when later (push (list raw) names))
              (setq environment (el-hir-bind-lexical name (cdr pair) environment (eq kind :open)))))))
    (unless names (return-from el-hir-bind-variables (funcall emit environment)))
    (let ((body (el-hir-closure nil nil (lambda () (funcall emit environment)))))
      (if (and (not *el-inspect-source*) (null (cdr names)) (symbolp (car names)))
          (el-hir-bind-one (car names) (car values) body)
          (let ((targets (el-hir-constant (nreverse names)))
                (inputs (miricl-compiler::hir-emit :list (nreverse values) :single nil :allocation)))
            (if (and *el-inspect-source* (not (member kind '(:parameter :sequential))))
                (el-hir-call 'el-bind-inspected-let targets inputs body)
                (el-hir-call 'el-bind-variables targets inputs body (el-hir-constant *el-inspect-source*))))))))

(defun el-read-eval-cell (cell)
  (if (functionp cell) (funcall cell) (cdr cell)))

(defun el-eval-cell (entry)
  (or (and *el-outer-accessors* (gethash entry *el-outer-accessors*)) entry))

(defun el-write-eval-cell (cell value)
  (if (functionp cell) (funcall cell value) (rplacd cell value))
  value)

(defun el-hir-variable (name environment &optional value)
  (let* ((binding (assoc name environment))
         (external (and (not binding) (cdr (assoc name *el-eval-bindings*)))))
    (cond
      ((or external (member binding *el-open-bindings*))
       (let ((cell (miricl-compiler::hir-read-variable (or external name) environment)))
         (if value (el-hir-call 'el-write-eval-cell cell value) (el-hir-call 'el-read-eval-cell cell))))
      ((and binding (not (miricl-compiler::hir-binding-special-p (cdr binding))))
       (if value (miricl-compiler::hir-write-variable name value environment)
           (miricl-compiler::hir-read-variable name environment)))
      (value (el-hir-call 'el-set (el-hir-constant name) value))
      (t (el-hir-call 'el-value (el-hir-constant name))))))

(defun el-lower-progn (forms environment)
  ;; A sequence shares its declarations with later forms in the same
  ;; scope. This includes PROGN generated by a macro in a call argument.
  (let ((result nil))
    (dolist (form forms)
      (setq result (el-lower form environment t)))
    (or result (el-hir-constant nil))))

(defun el-body (forms environment)
  (let ((*el-local-specials* *el-local-specials*))
    (el-lower-progn forms environment)))

(defun el-lower-let (form environment sequential)
  (el-arity form 1)
  (let ((bindings (second form)))
    ;; A non-list has no bindings to lower. Signal only if execution
    ;; reaches this form, with its surrounding condition handlers active.
    (unless (listp bindings)
      (return-from el-lower-let
        (el-hir-call 'el-wrong-type (el-hir-constant "listp") (el-hir-constant bindings))))
    (el-list-length bindings)
    (let ((remaining (copy-list bindings)) (*el-open-bindings* *el-open-bindings*))
      (labels ((initializer (local)
                 (let ((binding (pop remaining)))
                   (when (consp binding) (el-arity binding 0 1))
                   (cons (if (consp binding) (car binding) binding)
                         (el-lower (and (consp binding) (second binding)) local))))
               (body (local) (el-body (cddr form) local))
               (extend (local)
                 ;; Each LET* initializer sees all earlier bindings.
                 (loop while remaining do
                   (let* ((pair (initializer local))
                          (name (el-writable-symbol (el-hir-name (car pair)))))
                     (when (el-dynamic-name-p name nil)
                       (return-from extend
                         (el-hir-bind-variables (list (cons name (cdr pair))) local #'extend :sequential)))
                     (setq local (el-hir-bind-lexical name (cdr pair) local))))
                 (body local)))
        (if sequential (extend environment)
            ;; oclosure--lambda marks the slot LET with oclosure--fix-type.
            (el-hir-bind-variables
             (loop while remaining collect (initializer environment)) environment #'body
             (when (and *el-lexical* (el-guest-form-p (third form) "oclosure--fix-type"))
               :open)))))))

(defun el-lower-cond (clauses environment)
  (if (null clauses)
      (el-hir-constant nil)
      (let ((clause (car clauses)))
        (el-list-length clause)
        (setq clause (copy-list clause))
        (let ((test (el-lower (car clause) environment)))
          (el-hir-branch test
                         (lambda () (if (cdr clause) (el-body (cdr clause) environment) test))
                         (lambda () (el-lower-cond (cdr clauses) environment)))))))

(defun el-lower-boolean (forms environment and-p)
  (if (null forms)
      (el-hir-constant and-p)
      (let ((test (el-lower (car forms) environment)))
        (if (null (cdr forms))
            test
            (flet ((done () test)
                   (more () (el-lower-boolean (cdr forms) environment and-p)))
              (if and-p (el-hir-branch test #'more #'done)
                  (el-hir-branch test #'done #'more)))))))

(defun el-lambda-parameters (parameters &optional invalid closure)
  ;; Only closure construction can defer a bad signature until invocation.
  ;; Generic functions and methods need a usable parameter list immediately.
  (el-list-length parameters)
  (let ((state :required) (result nil))
    (dolist (parameter parameters)
      (when (and (not (symbolp parameter)) (el-symbol-with-pos-p parameter)
                 (or closure (el-positions-enabled-p)))
        (setq parameter (el-symbol-with-pos-symbol parameter)))
      (cond
        ((not (symbolp parameter)) (return (setq state :invalid)))
        ((eq parameter (el-intern "&optional"))
         (unless (eq state :required) (return (setq state :invalid)))
         (setq state :optional)
         (push '&optional result))
        ((eq parameter (el-intern "&rest"))
         (unless (member state '(:required :optional)) (return (setq state :invalid)))
         (setq state :rest)
         (push '&rest result))
        (t
         (when (eq state :done) (el-error "Unexpected argument after &rest parameter"))
         (when (eq state :rest) (setq state :done))
         (push (el-writable-symbol parameter) result))))
    (if (member state '(:invalid :rest))
        (or invalid (el-signal "invalid-function" (list (list (el-intern "lambda") parameters))))
        (nreverse result))))

(defun el-emit-lambda (name parameters body environment)
  ;; Preserve repeated guest bindings but give duplicate HIR slots distinct names.
  ;; Also give the metadata producer the normal body value, excluding
  ;; the separate arity error path, and the block after the argument
  ;; checks. Do not retain HIR on the closure.
  (let (result start)
    (values
     (el-hir-closure
      name (loop for tail on parameters for arg = (car tail)
                 collect (if (member arg (cdr tail)) (make-symbol (symbol-name arg)) arg))
      (lambda ()
        (setq start miricl-compiler::*hir-block*)
        (let ((index 0) (rest nil) (pairs nil)
              (*el-open-bindings* *el-open-bindings*))
          (dolist (parameter parameters)
            (cond ((eq parameter '&rest) (setq rest t))
                  ((not (eq parameter '&optional))
                   (push (cons parameter (el-hir-argument index rest)) pairs)
                   (incf index))))
          (setq result
                (el-hir-bind-variables (nreverse pairs) environment
                                       (lambda (local) (el-body (copy-list body) local)) :parameter))))
      (or *el-lexical* (remove '&rest (remove '&optional parameters)) t))
     result start)))

(defun el-load-code (wire)
  (let ((miricl-compiler::*hir-transient-locations* t))
    (ecase *el-evaluation-mode*
      (:hir (miricl-compiler:load-hir-code wire))
      (:native (miricl-compiler::compile-native-hir wire :name 'submission)))))

(miricl:target-case
  (:wasi
   ;; Without weak keys, keep metadata on the callable itself. A global
   ;; function table would retain every documented closure and its captures.
   (defclass el-hir-lambda (miricl-mop:funcallable-standard-object)
     ((info :initarg :info))
     (:metaclass miricl-mop:funcallable-standard-class)))
  (t))

(defun el-callable-info (function)
  (miricl:target-case
    (:wasi (when (typep function 'el-hir-lambda) (slot-value function 'info)))
    (t (when *el-lambda-metadata* (gethash function *el-lambda-metadata*)))))

(defun el-lambda-info (function)
  (declare (inline el-callable-info))
  (when (el-guest-form-p function "macro") (setq function (cdr function)))
  (el-callable-info function))

(defvar *el-generics*)
;; FUNC-ARITY describes the public Elisp arguments. The private CLOS
;; lambda list contains just the values needed for method selection.
;; PRIMARY records a real :default, a private fallback method, or NIL
;; if we must distinguish no applicable method from no primary method.
(defstruct el-generic name parameters arity order function keys methods primary)

(defun el-note-native-parameters (fn parameters)
  ;; Preserve the direct call path of ordinary closures. Only native
  ;; functions without the editor's metadata need this weak entry.
  (unless *el-native-parameters*
    (setq *el-native-parameters* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
  (setf (gethash fn *el-native-parameters*) parameters)
  fn)

(defun el-function-parameters (fn)
  (let ((subr (gethash fn *el-primitives*))
        (info (el-lambda-info fn))
        (gf (gethash fn *el-generics*)))
    (when subr (return-from el-function-parameters (cdr subr)))
    (when info (return-from el-function-parameters (getf info :args)))
    (when gf (return-from el-function-parameters (el-generic-parameters gf))))
  (when *el-native-parameters*
    (multiple-value-bind (args present) (gethash fn *el-native-parameters*)
      (when present (return-from el-function-parameters args))))
  ;; The same exported HIR used by DISASSEMBLE includes parameter slots.
  ;; Native WASI closures retain their signatures on the callable.
  (let ((code (miricl-compiler::compiler-primitive 44 fn)))
    (unless code (el-error "Closure argument list unavailable"))
    (svref (svref (svref (car code) 1) (cdr code)) 8)))

;; Walk the recorded guest call frames, resolving BASE and aliases the
;; same way for one frame and for a complete traversal.
(defun el-backtrace-from (base)
  (if (null base) *el-frames*
      (let ((offset 0))
        (when (and (consp base) (typep (car base) 'fixnum))
          (setq offset (car base) base (cdr base)))
        (let ((fn (el-indirect base)))
          (when fn
            (el-nthcdr offset
                       (member fn *el-frames*
                               :key (lambda (frame) (el-indirect (second frame))))))))))

(defun el-apply-frame (function frame)
  (when frame
    (let ((state (first frame)))
      (el-funcall function (if (el-live-frame-p state) (el-live-frame-evaluated state) t)
                  (second frame) (copy-list (cddr frame)) nil))))

(defun el-primitive-frames (frame)
  ;; A primitive reached from evaluated source already has a frame.
  ;; Compiled code calls it directly, without a pending argument frame.
  (if (and *el-active-frame* (eq *el-active-frame* (caar *el-frames*))
           (eq (el-indirect (cadar *el-frames*)) (el-indirect (second frame))))
      *el-frames*
      (cons frame *el-frames*)))

(defun el-backtrace-site (number base)
  (unless (and (typep number 'fixnum) (>= number 0)) (el-wrong-type "wholenump" number))
  (or (car (el-nthcdr number (el-backtrace-from base)))
      (el-error "Activation frame not found!")))

(defun el-local-snapshot (binding)
  (cons (car binding) (el-read-eval-cell (el-eval-cell binding))))

(def-el "backtrace--locals" (number &optional base)
  ;; GNU also selects the preceding frame before testing either for existence.
  (when (eql number 0) (el-wrong-type "wholenump" -1))
  (let* ((*el-frames* (el-primitive-frames (list t (el-intern "backtrace--locals") number base)))
         (frame (el-backtrace-site number base))
         (state (first frame)))
    (when (el-live-frame-p state)
      (let ((locals nil) (lexical nil) (after nil))
        (dolist (binding (el-live-frame-bindings state))
          (let ((cell (cdr binding)))
            (if (el-local-binding-p cell)
                (unless (consp (el-local-binding-table cell))
                  (push (cons (car binding) (el-local-binding-value cell)) locals))
                (progn
                  (setq after locals)
                  (push (el-local-snapshot binding) lexical)))))
        ;; LET extends the environment after its dynamic bindings. LET*
        ;; extends it at the first lexical binding. Each records the whole
        ;; lexical environment, including outer variables, just once.
        (when (and lexical (not (el-live-frame-evaluated state)))
          (dolist (entry (el-live-frame-caller state))
            (when (consp entry) (push (el-local-snapshot entry) lexical))))
        (if (and after (eq (el-operator (second frame)) :let*))
            (nconc (ldiff locals after) lexical after)
            (nconc locals lexical))))))

(defun el-swap-save (save)
  ;; Each entry pairs a shared exchange function with its current value.
  (setf (cdr save) (funcall (car save) (cdr save))))

(defun el-eval-in-frame (expression selected)
  ;; Visit the younger frames first. The oldest displaced binding of
  ;; each name is the one visible to the selected frame's caller.
  (let ((bindings (make-hash-table :test 'eq)) names cells unbound restore caller)
    (unwind-protect
         (progn
           (loop for stack on *el-frames* for state = (el-frame-state stack) do
             (dolist (save (el-live-frame-saves state))
               (el-swap-save save)
               (push save restore))
             (dolist (pair (el-live-frame-displaced state))
               (setf (gethash (car pair) bindings) (cdr pair)))
             (dolist (pair (el-live-frame-bindings state))
               (when (el-local-binding-p (cdr pair))
                 (setf (gethash (car pair) bindings) (el-local-binding-outer (cdr pair)))))
             (when (eq (car stack) selected)
               (setq caller (el-frame-caller stack))
               (return)))
           (maphash (lambda (name cell)
                      (if (eq cell *el-void*) (push name unbound)
                          (progn (push name names) (push cell cells))))
                    bindings)
           ;; PROGV unwinds even on a signal or throw. Both environments hold
           ;; live cells, so assignment in the debugger survives resumption.
           (progv (nconc names unbound) cells (eval-form expression caller)))
      (mapc #'el-swap-save restore))))

(def-el "backtrace-eval" (expr number &optional base)
  (let ((*el-frames* (el-primitive-frames (list t (el-intern "backtrace-eval") expr number base))))
    (el-eval-in-frame expr (el-backtrace-site number base))))

(def-el "backtrace-frame--internal" (function number base)
  (unless (and (typep number 'fixnum) (>= number 0)) (el-wrong-type "wholenump" number))
  (let* ((frame (list t (el-intern "backtrace-frame--internal") function number base))
         (*el-frames* (el-primitive-frames frame)))
    (el-apply-frame function (car (el-nthcdr number (el-backtrace-from base))))))

(defun el-mapbacktrace (function &rest bases)
  ;; Leave out an omitted BASE in the argument list of the current frame.
  (let* ((frame (list* t (el-intern "mapbacktrace") function bases))
         (*el-frames* (el-primitive-frames frame)))
    (dolist (entry (el-backtrace-from (car bases)))
      (el-apply-frame function entry))))
(el-primitives ("mapbacktrace" (function &optional base) el-mapbacktrace))

(defun el-positioned-entry (function entry)
  ;; GNU validates the signature at invocation. Both direct callers and
  ;; the debugger's frame path enter through the installed body.
  (lambda (&rest args)
    (unless (el-positions-enabled-p) (el-signal "invalid-function" (list function)))
    (apply entry args)))

(defun el-lambda-entry (info)
  ;; A deferred or replaced body can change in place after installation.
  (or (if (eq (car info) :entry) (cadr info) (getf info :entry))
      (el-force-definition info)))

(defun el-install-lambda (info)
  (declare (inline el-lambda-entry))
  ;; A named Lisp frame is visible even after compilation, including through
  ;; an existing reference after the definition has been replaced. The
  ;; native body remains a direct call, with no compiler on the hot path.
  (let (function)
    (setq function
          (lambda (&rest args)
            ;; DEFALIAS can give a closure its first name after creation.
            ;; Open closures can have additional fields before :NAME.
            (let* ((fields (and (eq (car info) :entry) (cddr info)))
                   (name (if (eq (car fields) :name) (cadr fields) (getf info :name)))
                   (*el-frames* (cons (list* t (or name function) args) *el-frames*)))
              (apply (el-lambda-entry info) args))))
    (miricl:target-case
      (:wasi
       (let ((object (make-instance 'el-hir-lambda :info info)))
         (miricl-mop:set-funcallable-instance-function object function)
         (setq function object)))
      (t
       (unless *el-lambda-metadata*
         (setq *el-lambda-metadata* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
       (setf (gethash function *el-lambda-metadata*) info)))
    (when (getf info :positioned-arguments)
      (let ((entry (getf info :entry)))
        (if entry
            (setf (getf info :entry) (el-positioned-entry function entry))
            (setf (getf info :positioned-arguments) function))))
    function))

(defun el-note-lambda (function info)
  (el-install-lambda (list* :entry function (copy-list info))))

(defun el-note-open-lambda (function doc env body info &optional (iform nil copy))
  (let ((metadata (copy-list info)))
    (when copy
      (setf (getf metadata :name) nil (getf metadata :interactive) iform))
    ;; A native command factory returns its entry and argument reader together.
    (when (consp function)
      (setf (getf metadata :interactive-entry) (cdr function))
      (setq function (car function)))
    (setf (getf metadata :doc) doc)
    (el-install-lambda (list* :entry function :env env :source-body body metadata))))

(defun el-open-environment (names &rest cells)
  (el-build-environment names cells (list t)))

(defun el-source-environment (specials names &rest cells)
  ;; A nonempty lexical environment needs no trailing T. Keep a fresh
  ;; list spine, since the reflected value is accessible to Elisp.
  (el-build-environment names cells (if specials (copy-list specials) (unless cells (list t)))))

(defun el-build-environment (names cells env)
  ;; OClosure copies replace the slot pairs and share the remaining
  ;; environment. Retain the accessors for those outer native bindings,
  ;; so a copy still sees SETQ by a sibling or the enclosing function.
  (let (accessors)
    (declare (ignorable accessors))
    (loop for name in names for cell in cells do
      (when (functionp cell)
        (let ((pair (cons name (funcall cell))))
          (miricl:target-case
            (:wasi (push (cons pair cell) accessors))
            (t
             (unless *el-outer-accessors*
               (setq *el-outer-accessors* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
             (setf (gethash pair *el-outer-accessors*) cell)))
          (setq cell pair)))
      (push cell env))
    (miricl:target-case
      (:wasi
       ;; Only the closure retains its accessors. Refresh the same pairs
       ;; for each inspection without ever sharing a global strong table.
       (if accessors
           (lambda ()
             (dolist (entry accessors env)
               (rplacd (car entry) (funcall (cdr entry)))))
           env))
      (t env))))

(defun el-reflect-environment (env)
  (miricl:target-case
    (:wasi (if (functionp env) (funcall env) env))
    (t
     (when (and *el-outer-accessors* (consp env))
       (el-list-length env)
       (dolist (entry env)
         (let ((access (and (consp entry) (gethash entry *el-outer-accessors*))))
           (when access (rplacd entry (funcall access))))))
     env)))

(defun el-hir-open-environment (environment &optional (specials nil source))
  (if *el-lexical*
      (multiple-value-bind (names cells) (el-hir-lexical-cells environment)
        (if source
            (apply #'el-hir-call 'el-source-environment (el-hir-constant specials)
                   (el-hir-constant names) cells)
            (apply #'el-hir-call 'el-open-environment (el-hir-constant names) cells)))
      (el-hir-constant nil)))

(defun el-compiled-body (function)
  ;; Return the installed implementation without triggering compilation.
  (when (el-guest-form-p function "macro") (setq function (cdr function)))
  (getf (el-lambda-info function) :entry function))

(defun el-hir-interactive (spec environment)
  ;; The argument reader and command body are siblings. The reader runs
  ;; before the command's parameters are bound and shares its outer cells.
  (el-hir-closure nil nil (lambda () (el-body (list spec) environment))))

(defun el-emit-command (name parameters body environment spec)
  (let ((entry (el-emit-lambda name parameters body environment)))
    (if spec (el-hir-call 'cons entry (el-hir-interactive spec environment)) entry)))

(defun el-hir-lambda-info (info environment)
  (let ((spec (getf info :interactive-spec)))
    (if spec
        (el-hir-call 'list* (el-hir-constant :interactive-entry)
                     (el-hir-interactive spec environment) (el-hir-constant info))
        (el-hir-constant info))))

(defun el-install-prepared-definition (info entry)
  ;; A replacement entry need not return the same values.
  (dolist (key '(:result-description :record-tags))
    (when (getf info key) (setf (getf info key) nil)))
  (when (getf info :interactive-spec)
    (setf (getf info :interactive-entry) (cdr entry))
    (setq entry (car entry)))
  (when (getf info :positioned-arguments)
    (setq entry (el-positioned-entry (getf info :positioned-arguments) entry))
    (setf (getf info :positioned-arguments) t))
  (setf (getf info :entry) entry (getf info :body) nil)
  entry)

(defun el-prepare-definition (info &optional loader)
  ;; A completed expansion survives a later macro failure. A macro can call
  ;; a prepared function before its file is emitted, using the same wire.
  (or (getf info :entry)
      (let ((*el-evaluation-mode* (getf info :mode))
            (*el-lexical* (getf info :lexical))
            (*el-local-specials* (getf info :specials))
            (*el-source-file* (getf info :file))
            (*el-current-range* nil) (*el-source-ranges* nil) (*el-current-function* nil)
            (*el-lowering-path* nil) (*el-eval-bindings* nil)
            (spec (getf info :interactive-spec))
            (wire (getf info :expanding)))
        (when (eq wire t)
          (el-error "Recursive expansion of ~A in ~A" (getf info :name) *el-source-file*))
        (setf (getf info :expanding) t)
        (unwind-protect
             (progv (list (el-intern "lexical-binding"))
                 (list (el-binding-value (el-intern "lexical-binding") *el-lexical*))
               (unless wire
                 (let ((body (getf info :body)))
                   (el-list-length body)
                   (setq wire
                         (el-hir-payload
                          nil
                          (lambda ()
                            (el-emit-command (getf info :name) (el-lambda-parameters (getf info :args) nil t)
                                             body nil spec))
                          nil))))
               (if loader
                   (let ((entry (funcall (funcall loader wire))))
                     ;; A macro can call a generated function before returning
                     ;; it as a file constant. Keep the expansion in the
                     ;; detached compiler so emitting it cannot replay macros.
                     (when *el-file-factories* (setf (gethash info *el-file-factories*) wire))
                     (el-install-prepared-definition info entry))
                   wire))
          (setf (getf info :expanding) (unless (getf info :entry) wire))))))

(defun el-force-definition (info)
  (el-prepare-definition info #'el-load-code))

(defun el-defer-definition (description &optional wire)
  ;; A reference obtained through symbol-function must keep its identity
  ;; across compilation, redefinition and image restore.
  ;; Copy the description and reserve the linker slots before the queue
  ;; and wrapper share this plist. Keep the leading fields together.
  (let ((info (list* :entry nil
                     (append description
                             (if (getf description :interactive-spec)
                                 (list :expanding wire :interactive-entry nil)
                                 (list :expanding wire))))))
    (unless wire (push info (car *el-deferred-functions*)))
    (el-install-lambda info)))

(defun el-load-definition-group (prepared)
  ;; One root per submission gives each factory and its children their own
  ;; literal bank. No symbol binding is changed when publishing a body.
  (let ((pending (remove-if (lambda (pair) (getf (car pair) :entry)) prepared))
        (miricl-compiler::*hir-transient-locations* t))
    (cond
      ((null pending) nil)
      ((null (cdr pending)) (el-force-definition (caar pending)))
      (t
       (let* ((groups (loop for pair in pending
                            collect (miricl-compiler:hir-unit-functions
                                     (miricl-compiler::hir-code-to-unit (cdr pair)))))
              (unit (miricl-compiler::make-hir-unit-record
                     (loop for group in groups append group))))
         (multiple-value-bind (bytes pools debug)
             (miricl-compiler:emit-native-module unit :entries (mapcar #'car groups))
           (unwind-protect
                (progn
                  (when debug (miricl-compiler::compiler-primitive 34 nil debug 0))
                  (loop for pair in pending for pool in pools for index from 0 do
                    (el-prepare-definition
                     (car pair)
                     (lambda (wire)
                       (declare (ignore wire))
                       (multiple-value-bind (factory native)
                           (miricl-compiler::compiler-primitive 17 (cons bytes index) pool 'submission)
                         (unless native (error "This host cannot instantiate compiled Wasm modules."))
                         (setq factory (miricl-compiler::compiler-primitive 30 factory 0))
                         (if debug
                             (miricl-compiler::compiler-primitive 34 factory debug
                                                                  (svref (svref debug 2) index))
                             factory))))))
             (when debug (miricl-compiler::compiler-primitive 34 nil nil 0)))))))))

(defun el-finish-definitions ()
  ;; Keep the live queue intact until installation succeeds. If expansion
  ;; adds definitions, emit this prefix and resume at the new head.
  (loop for pending = (car *el-deferred-functions*) while pending do
    (let ((tail pending) (file (getf (car pending) :file)) (prepared nil))
      (if (eq (getf (car pending) :mode) :native)
          (loop while (and tail (eq pending (car *el-deferred-functions*))
                           (eq (getf (car tail) :mode) :native)
                           (equal (getf (car tail) :file) file)) do
            (let ((info (pop tail)))
              (unless (getf info :entry)
                (push (cons info (el-prepare-definition info)) prepared))))
          (el-force-definition (pop tail)))
      (when prepared (el-load-definition-group (nreverse prepared)))
      (when (eq pending (car *el-deferred-functions*))
        (setf (car *el-deferred-functions*) tail))))
  (values))

(defun el-invalid-lambda (info)
  ;; GNU funcall_lambda checks the argument list when the closure is
  ;; called. Keep the rejected signature out of the HIR parameter slots.
  (let (fn)
    (setq fn (el-note-lambda (lambda (&rest args)
                               (declare (ignore args))
                               (el-signal "invalid-function" (list fn)))
                             info))))

(defun el-bind-eval-cells ()
  ;; Both eval and the native open-closure factory receive live lexical
  ;; cells. Private HIR names keep guest parameters free to shadow them.
  (let (environment)
    (loop for (nil . key) in *el-eval-bindings* for index from 0 do
      (setq environment (miricl-compiler::hir-bind-value key (el-hir-argument index) environment nil)))
    environment))

(defun el-open-syntax (args body interactive)
  ;; Save the edges of the original graph before expansion. An in-place
  ;; edit can leave the root EQ, and EQUAL can hide a new quoted object.
  (let ((work (list args body interactive)) (seen (make-hash-table :test 'eq)) (saved nil))
    (loop while work for object = (pop work)
          when (and (or (consp object) (vectorp object)) (not (gethash object seen))) do
      (setf (gethash object seen) t)
      (cond ((consp object)
             (push (list* object (car object) (cdr object)) saved)
             (push (car object) work)
             (push (cdr object) work))
            (t
             (push (cons object (copy-seq object)) saved)
             (unless (or (el-string-p object) (bit-vector-p object))
               (loop for item across object do (push item work))))))
    saved))

(defun el-open-syntax-current-p (saved)
  ;; Guest EQ may ignore a change of position in quoted data.
  (loop for (object . old) in saved
        always (if (consp object)
                   (and (el-object-eq (car object) (car old)) (el-object-eq (cdr object) (cdr old)))
                   (and (= (length object) (length old))
                        (every (if (el-vector-p object) #'el-object-eq #'eql) object old)))))

(defun el-call-open-factory (factory env)
  ;; The final T marks lexical binding. Slot pairs pass through unchanged,
  ;; while a reflected outer pair resolves to its original read/write cell.
  (apply factory (loop for (pair . more) on env while more collect (el-eval-cell pair))))

(defun el-register-open-lambda (factory doc env description)
  ;; Each instance owns a fresh (T) tail. GNU's copier shares that tail
  ;; even when it replaces every slot, including on a copy of a copy.
  (unless *el-open-factories*
    (setq *el-open-factories* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
  (setf (gethash (last env) *el-open-factories*) (cons factory description))
  (el-note-open-lambda (el-call-open-factory factory env)
                       doc env (second description) (first description)))

(defun el-copy-open-lambda (args body env doc iform)
  (when (and *el-open-factories* (consp env))
    (let* ((size (el-list-length env)) (tail (last env))
           (site (and (eq (car tail) t) (gethash tail *el-open-factories*))))
      (when site
        (destructuring-bind (factory info source names saved) site
          (let ((interactive (getf info :interactive)))
            (when (and (eq source body) (eq args (getf info :args))
                       (= size (1+ (length names)))
                       (loop for name in names for pair in env
                             always (and (consp pair) (eq name (el-writable-symbol (car pair)))))
                       (el-open-syntax-current-p saved)
                       ;; The copier constructs a fresh (interactive SPEC).
                       (or (eq interactive iform)
                           (and (el-guest-form-p iform "interactive") interactive
                                (eq (second interactive) (second iform))
                                (eq (cddr interactive) (cddr iform)))))
              (el-note-open-lambda (el-call-open-factory factory env)
                                   doc env body info iform))))))))

(defun el-hir-open-factory (name parameters body environment doc info)
  (multiple-value-bind (names cells) (el-hir-lexical-cells environment)
    ;; EL-OPEN-ENVIRONMENT pushes each incoming cell onto its result.
    (let* ((ordered (reverse names))
           (source (or body (list nil)))
           (saved (el-open-syntax (getf info :args) source (getf info :interactive)))
           (*el-eval-bindings* (loop for variable in ordered collect (cons variable (gensym))))
           (factory (el-hir-closure nil (mapcar #'cdr *el-eval-bindings*)
                      (lambda ()
                        (el-emit-command name parameters body (el-bind-eval-cells)
                                         (getf info :interactive-spec))))))
      (el-hir-call 'el-register-open-lambda factory doc
                   (apply #'el-hir-call 'el-open-environment (el-hir-constant names) cells)
                   (el-hir-constant (list info source ordered saved))))))

(defun el-lambda-header (body &optional computed)
  (let ((doc (when (and (not computed) (el-string-p (car body)) (cdr body)) (pop body)))
        interactive declarations)
    (loop while (or (el-guest-form-p (car body) "declare")
                    (el-guest-form-p (car body) "interactive"))
          do (el-list-length (car body))
             (if (el-guest-form-p (car body) "interactive")
                 (setq interactive (pop body))
                 (push (pop body) declarations)))
    (values body doc interactive (nreverse declarations))))

(defun el-lambda-description (name arguments doc interactive declarations positioned &optional native-arity)
  ;; Frames and command completion read the leading fields repeatedly.
  ;; Keep the common file metadata at the end for literal sharing.
  (let ((fields (list :args arguments :declarations declarations :mode *el-evaluation-mode*
                      :lexical *el-lexical* :file *el-source-file*)))
    (when positioned (setq fields (list* :positioned-arguments t fields)))
    (when native-arity (setq fields (list* :native-arity native-arity fields)))
    (list* :name name :doc doc :interactive interactive fields)))

(defun el-source-specials (context)
  ;; Reconstructing a factory must also restore declarations used only
  ;; by its nested lambdas. Leave macro expansion pairs opaque.
  (when *el-local-specials*
    (let (used)
      (labels ((visit (entries)
                 (dolist (entry entries)
                   (cond ((symbolp entry)
                          (when (member entry *el-local-specials*) (pushnew entry used)))
                         ((eq (car entry) :lambda) (visit (cdr entry)))))))
        (visit context))
      (nreverse used))))

(defun el-hir-source-lambda (name parameters body environment doc info trim)
  (let* ((outer *el-source-context*)
         (*el-source-context* (unless *el-compiling-library* (list nil)))
         ;; A debugger frame needs the closure's own environment. Capturing
         ;; the enclosing frame here would keep every outer binding alive,
         ;; including those unused by the function. Fill the shared cell
         ;; once the compiler has collected the actual free variables.
         (frame (and *el-inspect-source* *el-lexical* environment
                     (miricl-compiler::hir-bind-value
                      '%el-frame-environment (el-hir-constant nil) environment nil)))
         (fn (multiple-value-bind (entry value)
                 (el-emit-lambda name parameters body (or frame environment))
               (when (and value (eq *el-evaluation-mode* :native) (not *el-compiling-library*))
                 (let ((results (el-hir-result-description value)))
                   (when results
                     (setf (getf info :result-description) results)
                     (when (and *el-lexical* (null (car results)) (eq (cdr results) (el-intern "boolean")))
                       (let ((tags (el-hir-record-tags value)))
                         (when tags (setf (getf info :record-tags) tags)))))))
               entry))
         (context (car *el-source-context*)))
    ;; Compare the actual expansions and special bindings, including
    ;; those in nested lambdas, without invoking macros a second time.
    (when context
      (setf (getf info :context) context)
      (when outer (push (cons :lambda context) (car outer))))
    ;; An ordinary lambda retains only the cells used by its body, including
    ;; transitive captures. Open closures, interactive forms and Edebug
    ;; can need the whole scope.
    (let ((visible environment))
      (when (and trim *el-lexical*)
        (let* ((instruction (miricl-compiler::hir-value-producer fn))
               (function (first (miricl-compiler::hir-instruction-attributes instruction)))
               (captures (miricl-compiler::hir-function-captures function)))
          (setq visible (remove-if-not (lambda (entry) (member (cdr entry) captures)) environment))))
      (let* ((specials (cond ((and trim (or *el-eval-bindings* environment))
                              (el-source-specials context))
                             (*el-local-specials* (reverse *el-local-specials*))
                             ((not *el-eval-bindings*) '(t))))
             (env (el-hir-open-environment visible specials)))
        (when frame (miricl-compiler::hir-write-variable '%el-frame-environment env frame))
        (el-hir-call 'el-note-open-lambda fn doc env
                     (el-hir-constant (or body '(nil))) (el-hir-lambda-info info environment))))))

;; Inspect only freshly emitted anonymous closures. A known result must
;; bypass no other guest calls, writes, dynamic bindings or checkpoints.
;; The runtime constructor owns the new callable and rechecks the live
;; primitives. The original closure handles every other invocation.
(defun el-hir-predicate-block-p (block &rest calls)
  (dolist (op (miricl-compiler::hir-block-instructions block) (null calls))
    (case (miricl-compiler::hir-instruction-opcode op)
      ((:argument :constant :function-reference :primary :values :cell-new :cell-read :capture))
      (:call (unless (eq op (pop calls)) (return nil)))
      (t (return nil)))))

(defun el-hir-predicate-arm (block positive &optional next)
  ;; Check the short-circuit arm through its join to the return, or to
  ;; an enclosing join that has already passed the same checks.
  (let ((end (miricl-compiler::hir-block-terminator block)))
    (when (eq :branch (miricl-compiler::hir-instruction-opcode end))
      (let* ((arms (miricl-compiler::hir-instruction-attributes end))
             (arm (if positive (first arms) (second arms)))
             (test (el-hir-forwarded-test arm t)))
        (when (and test (el-hir-predicate-block-p arm))
          (let* ((jump (miricl-compiler::hir-block-terminator arm))
                 (join (first (miricl-compiler::hir-instruction-attributes jump)))
                 (exit (miricl-compiler::hir-block-terminator join))
                 (value (el-hir-input (miricl-compiler::hir-forwarded-result exit) :values)))
            (when (and (eq (miricl-compiler::hir-instruction-opcode exit) (if next :jump :return))
                       (eq next (first (miricl-compiler::hir-instruction-attributes exit)))
                       (eq (el-hir-input value :primary) (first (miricl-compiler::hir-block-parameters join)))
                       (el-hir-predicate-block-p join))
              (values (el-hir-call-origin test) (if positive (second arms) (first arms)) join))))))))

(defun el-hir-predicate-argument-p (value)
  (let ((arg (el-hir-origin (el-hir-input (el-hir-input value :cell-read) :cell-new) :argument)))
    (and arg (eql (first (miricl-compiler::hir-instruction-attributes arg)) 0))))

(defun el-hir-predicate-capture (value)
  ;; An open lexical binding or EVAL cell needs an accessor and cannot
  ;; pass this direct read of an enclosing lexical variable.
  (let ((cell (el-hir-input value :cell-read)))
    (when (el-hir-origin cell :capture)
      (let ((binding (miricl-compiler::hir-lexical-identity cell)))
        (unless (miricl-compiler::hir-binding-special-p binding) binding)))))

(defun el-hir-predicate-call (op role arity)
  (multiple-value-bind (name args resolver) (el-hir-invocation op)
    (when (and name (eq name (el-predicate-operator role)) (= (length args) arity))
      (values args resolver))))

(defun el-hir-predicate-null (block join)
  ;; A true NULL test on a free variable can finish a successful test.
  (let ((op (el-hir-predicate-arm block t join)))
    (multiple-value-bind (args resolver) (el-hir-predicate-call op :null 1)
      (let* ((read (el-hir-call-origin (first args)))
             (name (and (eq 'el-value (el-hir-operation read))
                        (miricl-compiler::hir-primary-constant (first (el-hir-call-args read))))))
        (and name (symbolp name) (el-hir-predicate-block-p block resolver read op) name)))))

(defun el-hir-predicate-property (block join get)
  ;; Either an equal name or the absence of the previously read property
  ;; suffices. Require both successful arms to return T.
  (multiple-value-bind (op rest inner) (el-hir-predicate-arm block t join)
    (multiple-value-bind (args resolver) (el-hir-predicate-call op :equal 2)
      (let ((string (el-hir-predicate-capture (first args)))
            (name (el-hir-call-origin (second args))))
        (multiple-value-bind (items lookup) (el-hir-predicate-call name :symbol-name 1)
          (when (and string (el-hir-predicate-argument-p (first items))
                     (el-hir-predicate-block-p block resolver lookup name op))
            (let ((negate (el-hir-predicate-arm rest t inner)))
              (multiple-value-bind (inputs resolve) (el-hir-predicate-call negate :not 1)
                (let ((cell (el-hir-input (first inputs) :cell-read)))
                  (and (eq get (el-hir-call-origin (el-hir-input cell :cell-new)))
                       (el-hir-predicate-block-p rest resolve negate)
                       string))))))))))

(defun el-hir-predicate (start)
  (multiple-value-bind (test rest join) (el-hir-predicate-arm start nil)
    (multiple-value-bind (name args resolver) (el-hir-invocation test)
      (cond
        ((and name (= (length args) 1) (el-hir-predicate-argument-p (first args))
              (el-symbol-test-p name) (el-hir-predicate-block-p start resolver test))
         (values name nil nil (el-hir-predicate-null rest join)))
        ((and name (eq name (el-predicate-operator :funcall)) (= (length args) 2)
              (el-hir-predicate-argument-p (second args)))
         (let ((delegate (el-hir-predicate-capture (first args))))
           (when delegate
             (when (el-hir-predicate-block-p start resolver test)
               (return-from el-hir-predicate (values name delegate)))
             (let ((get (loop for op in (miricl-compiler::hir-block-instructions start)
                              when (and (eq :call (miricl-compiler::hir-instruction-opcode op))
                                        (eq (el-hir-invocation op) (el-predicate-operator :get)))
                                return op)))
               (multiple-value-bind (inputs lookup) (el-hir-predicate-call get :get 2)
                 (let ((key (miricl-compiler::hir-primary-constant (second inputs))))
                   (when (and key (symbolp key) (el-hir-predicate-argument-p (first inputs))
                              (el-hir-predicate-block-p start lookup get resolver test))
                     (values name delegate key nil (el-hir-predicate-property rest join get)))))))))))))

(defun el-hir-note-predicate (fn parameters start)
  (multiple-value-bind (test delegate property free compared) (el-hir-predicate start)
    (when test
      (let ((absent (el-hir-constant nil)))
        (flet ((capture (binding tail)
                 (if (null binding) (cons absent tail)
                     (let* ((cell (miricl-compiler::hir-cell-for-binding binding))
                            (read (miricl-compiler::hir-emit :cell-read (list cell) :single nil :read))
                            (slot (cons read tail)))
                       ;; EL-HIR-UNIT finalizes each operand independently.
                       ;; Without a delegate a FUNCALL cannot be accelerated.
                       (push (list binding slot absent) *el-predicate-captures*)
                       slot))))
          (el-hir-invoke
           (miricl-compiler::hir-function-reference 'el-note-unary-predicate nil)
           (list* fn parameters (el-hir-constant test)
                  (capture delegate (list* (el-hir-constant property) (el-hir-constant free)
                                           (capture compared nil))))))))))

(defun el-lower-lambda (name arguments body environment)
  (let* ((parameters (el-lambda-parameters arguments :invalid t))
         (positioned (and (not (eq parameters :invalid)) (some #'el-symbol-with-pos-p arguments)))
         (computed (when (el-guest-form-p (car body) ":documentation")
                     (el-arity (car body) 1 1)
                     ;; Protect the following declarations across expansion.
                     (setq body (copy-list body))
                     (el-lower (second (pop body)) environment)))
         doc interactive declarations)
    (multiple-value-setq (body doc interactive declarations) (el-lambda-header body computed))
    ;; During source bootstrap, leave closed definitions unexpanded until
    ;; their macros are available. Lexical closures stay in the enclosing
    ;; HIR unit and share its ordinary capture cells.
    (let* ((preserve (and *el-lexical* (cdr body)
                          (eq (car body) (el-intern ":closure-dont-trim-context"))))
           (closed (and (not environment) (not *el-eval-bindings*)
                        (or (eq *el-library-initializer* miricl-compiler::*hir-function*)
                            (not (miricl-compiler::hir-function-parent miricl-compiler::*hir-function*)))))
           (literal (and closed (not name) *el-literal-initializer*
                         (eq *el-literal-initializer* miricl-compiler::*hir-function*)))
           (defer (and *el-deferred-functions* closed))
           ;; AREF and EQUAL also observe anonymous functions nested in
           ;; source forms. Do not retain source in precompiled libraries.
           (source (and (not name) *el-source-file* (not defer) (not *el-compiling-library*)))
           ;; Both the preload queue and detached file compiler emit
           ;; closed native functions. A queued function becomes a subr
           ;; only when its native entry is installed. Source submissions
           ;; and open closures keep their inspectable representation.
           (subr (and closed *el-compiling-library*
                      (eq *el-evaluation-mode* :native)
                      (if defer *el-source-file*
                          (and *el-file-expander*
                               (eq *el-library-initializer* miricl-compiler::*hir-function*)))
                      (not (or computed positioned *el-inspect-source*
                               (eq parameters :invalid)))))
           (argument-form (and (consp (cdr interactive)) (not (el-string-p (second interactive)))
                               (second interactive)))
           (file-command (and interactive (or *el-compiling-library* *el-file-expander*)))
           (info (when (or doc computed defer literal source subr *el-inspect-source* (eq parameters :invalid)
                           positioned
                           ;; The HIR signature alone loses repeated names
                           ;; when el-emit-lambda splits their argument slots.
                           (and (eq *el-evaluation-mode* :hir)
                                (loop for tail on parameters thereis (member (car tail) (cdr tail))))
                           (miricl:target-case (:wasi (eq *el-evaluation-mode* :native)) (t nil))
                           file-command
                           (and *el-lambda-metadata* (or closed interactive)))
                   (el-lambda-description name arguments doc interactive declarations positioned
                                          (and subr (el-argument-arity name parameters))))))
      ;; As in cconv-make-interpreted-closure, a lone keyword is a
      ;; return value. Edebug puts this marker before the real body.
      (when preserve (pop body))
      ;; Keep the public declaration for interactive-form. A replacement
      ;; installed by the user may still need the original lexical scope.
      (when (and file-command argument-form)
        ;; A closed command needs no retained body, but advice can still
        ;; ask for the environment of its argument reader. Reserve the
        ;; slot here, while we know there are no enclosing lexical cells.
        (nconc info (if (or environment *el-eval-bindings* computed)
                        (list :interactive-spec argument-form)
                        (list :interactive-spec argument-form :env nil))))
      (when (and *el-lexical* argument-form info *el-local-specials* (or computed (not defer)))
        (nconc info (list :specials *el-local-specials*)))
      (cond ((eq parameters :invalid)
             (el-hir-call 'el-invalid-lambda (el-hir-lambda-info info environment)))
            ((or computed source *el-inspect-source*
                 (and *el-lexical* argument-form info (or environment *el-eval-bindings*)))
             (let ((doc (or computed (el-hir-constant doc))))
               (if (and *el-lexical* *el-compiling-library* (eq *el-evaluation-mode* :native)
                        (miricl:target-case (:wasi nil) (t t)))
                   (el-hir-open-factory name parameters body environment doc info)
                   (el-hir-source-lambda name parameters body environment doc info
                                         (not (or computed argument-form preserve))))))
            (literal
             ;; A later expansion can quote the exact callback installed by
             ;; this initializer. Lower it once in the current source context
             ;; and share the factory through the file's literal graph.
             (let ((wire (el-hir-payload
                          nil (lambda () (el-emit-command name parameters body nil argument-form))
                          miricl-compiler::*hir-debug-info-enabled*)))
               (el-hir-constant (el-defer-definition (nconc info (list :body nil)) wire))))
            (defer
             (el-hir-call 'el-defer-definition
                          (el-hir-constant (nconc info (list :body body :specials *el-local-specials*)))))
            ;; Commands defined after startup need an interactive spec too.
            (info (el-hir-call 'el-note-lambda (el-emit-lambda name parameters body environment)
                               (el-hir-lambda-info info environment)))
            (t (multiple-value-bind (fn value start) (el-emit-lambda name parameters body environment)
                 (declare (ignore value))
                 (if (eq *el-evaluation-mode* :native)
                     (let ((args (el-hir-constant parameters)))
                       (or (and (not name) *el-lexical* (not miricl-compiler::*hir-debug-info-enabled*)
                                parameters (null (cdr parameters)) (not (member (car parameters) '(&optional &rest)))
                                (el-hir-note-predicate fn args start))
                           (el-hir-call 'el-note-native-parameters fn args)))
                     fn)))))))

(defun el-lower-condition-case (form environment)
  (el-arity form 2)
  (let* ((name (el-hir-name (second form)))
         (var (and name (el-writable-symbol name)))
         (body (el-hir-closure nil nil (lambda () (el-lower (third form) environment))))
         (success nil) (handlers nil))
    (dolist (clause (cdddr form))
      (unless (and (consp clause) (el-list-length clause))
        (el-error "Malformed condition-case clause"))
      (let* ((condition (car clause))
             (handler
               (el-hir-closure nil (list (or var (gensym)))
                 (lambda ()
                   (let ((*el-open-bindings* *el-open-bindings*))
                     (el-hir-bind-variables
                      (when var (list (cons var (el-hir-argument 0)))) environment
                      (lambda (local) (el-body (copy-list (cdr clause)) local)) :parameter))))))
        (when (el-symbol-with-pos-p condition)
          (el-hir-call 'el-check-positioned-handler (el-hir-constant condition))
          (setq condition (el-bare-symbol condition)))
        (if (eq condition (el-intern ":success"))
            (setq success handler)
            (let ((names (if (symbolp condition) (list condition) condition)))
              (el-list-length names)
              (mapc #'el-bare-symbol names)
              (push (el-hir-constant (copy-list names)) handlers)
              (push handler handlers)))))
    (apply #'el-hir-call 'el-handle body (or success (el-hir-constant nil)) (nreverse handlers))))

(defun el-check-positioned-handler (condition)
  (unless (el-positions-enabled-p)
    (el-error "Invalid condition handler: ~A" (print-elisp condition))))

(defun el-record-definition (symbol info)
  ;; Install source metadata only after the definition has been executed.
  (let ((space (if (member (getf info :kind) '(:defvar :defconst)) :variable :function)))
    (setf (gethash (cons space (getf info :name)) *el-definitions*) info))
  symbol)

(defun el-definition-info (symbol kind args doc)
  (multiple-value-bind (start end line column) (el-source-position *el-current-range*)
    (list :kind kind :name (el-symbol-name symbol) :args args :doc doc
          :file *el-source-file* :start start :end end :line line :column column)))

(defun el-lower-defun (form environment kind)
  (el-arity form 2)
  (let* ((symbol (el-writable-symbol (el-hir-name (second form))))
         (args (third form)) (body (cdddr form))
         (doc (when (and (el-string-p (car body)) (cdr body)) (car body)))
         (name (el-hir-constant symbol))
         (fn (el-lower-lambda symbol args body environment)))
    (el-hir-call (if (eq kind :defmacro) 'el-defmacro 'el-fset)
                 name fn (el-hir-constant doc) (el-hir-constant args))
    (el-hir-call 'el-record-definition name (el-hir-constant (el-definition-info symbol kind args doc)))))

(defun el-lower-defvar (form environment kind)
  (el-arity form (if (eq kind :defvar) 1 2) 3)
  (let* ((symbol (el-writable-symbol (el-hir-name (second form))))
         (name (el-hir-constant symbol)) (doc (fourth form)))
    (pushnew symbol *el-local-specials*)
    (when (cddr form)
      (el-hir-call 'el-mark-special name)
      (let ((value (if (eq kind :defconst)
                       (el-lower (third form) environment)
                       (el-hir-branch (el-hir-call 'el-toplevel-boundp name)
                                      (lambda () (el-hir-constant nil))
                                      (lambda () (el-lower (third form) environment))))))
        (el-hir-call (if (eq kind :defvar) 'el-defvar 'el-defconst)
                     name value (el-hir-constant doc))))
    (el-hir-call 'el-record-definition name (el-hir-constant (el-definition-info symbol kind nil doc)))))

(defvar *el-operators*
  (let ((table (make-hash-table :test 'eq)))
    (dolist (op '(:lambda :defun :defmacro :defsubst :prog2 :declare
                  :eval-and-compile :eval-when-compile :condition-case-unless-debug))
      (setf (gethash (el-intern (string-downcase (symbol-name op))) table) op))
    table))

(dolist (group '((0 :cond :and :or :progn :setq :interactive)
                 (1 :quote :function :prog1 :while :let :let* :defvar :catch :unwind-protect)
                 (2 :if :condition-case :defconst)))
  (dolist (op (cdr group)) (el-register-special op (car group))))

(defun el-late-call (site &rest cells)
  ;; Only a previously unbound operator takes this path. Its arguments
  ;; may be unevaluated macro syntax, including binding forms. Compile
  ;; once the operator exists, with live lexical cells as parameters.
  (destructuring-bind (entry form names mode lexical specials inspect) site
    (unless entry
      (el-list-length form)
      (unless (el-indirect (car form)) (el-signal "void-function" (list (car form))))
      (let ((*el-evaluation-mode* mode) (*el-lexical* lexical)
            (*el-inspect-source* inspect) (*el-open-bindings* nil)
            (*el-local-specials* specials) (*el-current-range* nil)
            (*el-source-ranges* nil) (*el-lowering-path* nil) (*el-current-function* nil)
            (*el-eval-bindings* (loop for name in names collect (cons name (gensym)))))
        (progv (list (el-intern "lexical-binding"))
            (list (el-binding-value (el-intern "lexical-binding") lexical))
          ;; A function takes over the pending call. A macro leaves it
          ;; pending while running the expansion in its own frame.
          (let ((expanded (el-macroexpand form nil t)))
            (setq entry (el-load-code (el-compile-form expanded nil (and inspect (eq expanded form))))))
          (setf (car site) entry))))
    (values (apply entry cells))))

(defun el-hir-accessor (name environment)
  ;; Passing a copy would lose SETQ and split escaping closures. The
  ;; accessor captures the very same binding as a normal nested lambda.
  (el-hir-closure nil (list '&optional (gensym))
    (lambda ()
      (el-hir-branch
       (miricl-compiler::hir-emit :argument-present nil :single '(0) :read)
       (lambda () (el-hir-variable name environment (el-hir-argument 0)))
       (lambda () (el-hir-variable name environment))))))

(defun el-hir-lexical-cells (environment)
  (let ((names nil) (cells nil))
    (dolist (entry environment)
      (let ((name (car entry)))
        (when (and (not (eq name '%el-frame-environment)) (eq (assoc name environment) entry)
                   (not (miricl-compiler::hir-binding-special-p (cdr entry)))
                   (not (rassoc name *el-eval-bindings*)))
          (push name names)
          (push (if (member entry *el-open-bindings*)
                    (miricl-compiler::hir-read-variable name environment)
                    (el-hir-accessor name environment)) cells))))
    (dolist (entry *el-eval-bindings*)
      ;; A trimmed environment contains only the captured EVAL cells.
      (when (and (assoc (cdr entry) environment) (not (assoc (car entry) environment)))
        (push (car entry) names)
        (push (miricl-compiler::hir-read-variable (cdr entry) environment) cells)))
    (values names cells)))

(defun el-lower-late-call (form environment)
  (multiple-value-bind (names cells) (el-hir-lexical-cells environment)
    (apply #'el-hir-call 'el-late-call
           (el-hir-constant (list nil form names *el-evaluation-mode* *el-lexical*
                                  *el-local-specials* *el-inspect-source*))
           cells)))

(defun el-enter-form (form environment specials)
  (let ((state (make-el-live-frame :caller (and environment
                                               (append specials (el-reflect-environment environment))))))
    (cons (list* state (car form) (cdr form)) *el-frames*)))

(defun el-apply-frame-body (function arguments)
  (declare (inline el-lambda-entry))
  ;; A frame is already in place. Enter the selected definition without
  ;; also pushing the definition's first installed name via its wrapper.
  (let ((info (el-lambda-info function))
        (list-entry (gethash function *el-list-entries*)))
    (cond (info (apply (el-lambda-entry info) arguments))
          (list-entry (funcall list-entry arguments))
          (t (apply function arguments)))))

(defun el-apply-in-frame (function arguments)
  ;; Keep the original operator, even if it is an alias or an operand
  ;; replaced its definition. The pending frame becomes the call frame.
  (let* ((frame (car *el-frames*)) (*el-active-frame* (first frame)))
    (setf (el-live-frame-evaluated (first frame)) t (cddr frame) arguments)
    (el-apply-frame-body function arguments)))

(defun el-invoke-in-frame (function &rest arguments)
  (el-apply-in-frame function arguments))

(defun el-evaluated-call (operator function arguments environment)
  ;; Native call templates and literal EVAL calls need no pending
  ;; operand frame, but their callees can inspect the caller too.
  (let* ((*el-active-frame* (make-el-live-frame :evaluated t :caller environment))
         (*el-frames* (cons (list* *el-active-frame* operator arguments) *el-frames*)))
    (el-apply-frame-body function arguments)))

(defun el-constructor-length (form)
  ;; Speculation must not signal on malformed data that EVAL might never see.
  (when (listp form)
    (let ((size (el-list-length form t)))
      (when (null (nthcdr size form)) size))))

(defun el-constructor-visit (form seen)
  ;; Only speculate on tree-shaped syntax. Repeated edges in quoted data
  ;; are fine. Expanding a shared executable subtree could multiply work.
  (loop for tail on form do
    (when (gethash tail seen) (throw 'el-decline-constructor nil))
    (setf (gethash tail seen) t)))

(defun el-constructor-shape (form seen)
  ;; Inspect syntax only. A changed constructor is fine. Before accepting
  ;; the native entry we will check the actual expansion, including all
  ;; the spliced forms. A hole in expression position requires a literal.
  (when (or (atom form) (not (el-constructor-length form)))
    (return-from el-constructor-shape :literal))
  (el-constructor-visit form seen)
  (flet ((child (x) (el-constructor-shape x seen)))
    (cond ((and (el-guest-form-p form "quote") (= (length form) 2)) (second form))
          ((el-guest-form-p form "list") (mapcar #'child (cdr form)))
          ((and (el-guest-form-p form "cons") (= (length form) 3))
           (cons (child (second form)) (child (third form))))
          ((el-guest-form-p form "append")
           (let ((parts (mapcar #'child (cdr form))))
             (if (every #'el-constructor-length parts)
                 (loop for part in parts append (copy-list part))
                 :literal)))
          ((and (el-guest-form-p form "mapcar") (= (length form) 3))
           (let ((fn (second form)))
             (when (and (el-guest-form-p fn "function") (eql (el-constructor-length fn) 2))
               (setq fn (second fn)))
             (if (and (el-guest-form-p fn "lambda")
                      (>= (or (el-constructor-length fn) 0) 3))
                 (list (list :spread (child (car (last fn)))))
                 :literal)))
          (t :literal))))

(defun el-constructor-pattern (form seen)
  ;; This pattern is only for matching a constructor's result. The body
  ;; itself is emitted as ordinary HIR in the producing file.
  (cond ((or (eq form :literal) (el-self-evaluating-p form)) :literal)
        ((symbolp form) form)
        ((or (atom form) (not (symbolp (car form)))
             (keywordp (car form)) (not (el-constructor-length form))) nil)
        (t
         ;; A replacement EVAL or a macro can discard these operands.
         ;; Following an alias here could signal on unused syntax. Only
         ;; classify direct special forms, then resolve the actual calls
         ;; and check literal syntax when matching the expansion.
         (let* ((fn (gethash (car form) *el-functions*))
                (op (and (el-special-form-p fn) (el-special-form-operator fn)))
                (args (cdr form)) children spread)
           (when (member op '(:quote :function)) (return-from el-constructor-pattern :literal))
           (el-constructor-visit form seen)
           (case op
             (:if (unless (cdr args) (return-from el-constructor-pattern nil)))
             ((:let :let*)
              (unless (and args (el-constructor-length (car args))
                           (every (lambda (x) (and (symbolp x) (not (keywordp x)))) (car args)))
                (return-from el-constructor-pattern nil))
              (push (cons :bindings (copy-list (pop args))) children))
             ((:progn :and :or nil))
             (otherwise (return-from el-constructor-pattern nil)))
           (dolist (arg args)
             (let* ((repeat (and (consp arg) (eq (car arg) :spread)))
                    (child (el-constructor-pattern (if repeat (second arg) arg) seen)))
               (unless child (return-from el-constructor-pattern nil))
               (when repeat
                 (unless (and (member op '(:and :or)) (not spread))
                   (return-from el-constructor-pattern nil))
                 (setq spread t child (list :spread child)))
               (push child children)))
           (list* (car form) op (nreverse children))))))

(defun el-constructor-lambda-p (operator)
  ;; GNU LAMBDA constructs (function (lambda ...)). Never speculate
  ;; by invoking a replacement expander while matching an expression.
  (let ((fn (gethash operator *el-functions*)))
    (and *el-constructor-lambda* (el-guest-form-p fn "macro")
         (eq (cdr fn) (first *el-constructor-lambda*))
         (eq (gethash (el-intern "list") *el-functions*) (second *el-constructor-lambda*))
         (eq (gethash (el-intern "cons") *el-functions*) (third *el-constructor-lambda*))
         (eq (el-operator (el-intern "function")) :function))))

(defun el-constructor-captures (pattern form &optional memo)
  ;; The private slots contain values, plus shallow copies of the operand
  ;; lists used for pending backtrace frames. Never use public syntax as
  ;; the argument storage of the command or retain its mutable spine.
  (cond ((eq pattern :literal)
         (unless (el-literal-form-p form) (throw 'el-decline-constructor nil))
         (el-literal-value form))
        ((eq pattern :lexical)
         ;; A generated LET* can name its temporary with MAKE-SYMBOL.
         ;; Keep its actual name and check every use, including captures.
         (unless (and (consp form) (= (el-list-length form) 1)
                      (consp (car form)) (= (el-list-length (car form)) 2))
           (throw 'el-decline-constructor nil))
         (destructuring-bind (name value) (car form)
           (unless (and name (symbolp name) (null (symbol-package name))
                        (not (el-special-p name)) (el-literal-form-p value))
             (throw 'el-decline-constructor nil))
           (setf (gethash :lexical memo) (el-writable-symbol name))
           (list (cons name (el-literal-value value)))))
        ((eq pattern :reference)
         (unless (and form (eq form (gethash :lexical memo))) (throw 'el-decline-constructor nil))
         form)
        ((symbolp pattern)
         (unless (eq pattern form) (throw 'el-decline-constructor nil)))
        ((eq (car pattern) :bindings)
         (unless (and (el-constructor-length form) (equal (cdr pattern) form))
           (throw 'el-decline-constructor nil))
         (mapcar #'el-writable-symbol form))
        ((eq (car pattern) :initializer)
         (unless (and (consp form) (= (el-list-length form) 1)
                      (consp (car form)) (= (el-list-length (car form)) 2)
                      (eq (caar form) (second pattern)))
           (throw 'el-decline-constructor nil))
         (el-constructor-captures (third pattern) (second (car form)) memo))
        (t
         (let ((operator (first pattern)) (op (second pattern)) (children (cddr pattern)))
           (unless (and (consp form) (eq operator (car form))
                        (cond ((eq op :lambda) (el-constructor-lambda-p operator))
                              (op (eq (el-operator operator) op))
                              (t (el-ordinary-call-p operator))))
             (throw 'el-decline-constructor nil))
           (let* ((args (cdr form)) (count (el-list-length args))
                  (slots (make-array (1+ (length children)))))
             (setf (svref slots 0) (copy-list form))
             (loop for tail on children for child = (car tail) for index from 1 do
               (setf (svref slots index)
                     (if (and (consp child) (eq (car child) :spread))
                         ;; Nested splices may repeat the very same subtree.
                         ;; Match it once per pattern but still call it at
                         ;; every position reached during actual execution.
                         (let* ((memo (or memo (make-hash-table :test 'eq)))
                                (seen (or (gethash child memo)
                                          (setf (gethash child memo) (make-hash-table :test 'eq)))))
                           (loop repeat (max 0 (- count (length (cdr tail))))
                                 for item = (pop args) do (decf count)
                                 collect (or (gethash item seen)
                                             (setf (gethash item seen)
                                                   (el-constructor-captures (second child) item memo)))))
                         (progn
                           (when (zerop count) (throw 'el-decline-constructor nil))
                           (decf count)
                           (el-constructor-captures child (pop args) memo)))))
             (unless (zerop count) (throw 'el-decline-constructor nil))
             slots)))))

(defun el-constructor-read (name environment)
  (loop for binding in environment
        when (and (consp binding) (eq (car binding) name)) return (cdr binding)
        finally (return (el-value name))))

(defun el-constructor-let (names environment slots body sequential &optional initial)
  (let (dynamic)
    (loop while names for name = (pop names) do
      (cond ((consp name) (push (el-frame-binding (car name) (cdr name) nil) environment))
            ((and environment (not (el-special-p name)))
             (push (el-frame-binding name nil nil) environment))
            ((and sequential environment)
             ;; Later lexical bindings in an inspected LET* do not
             ;; exist yet while a dynamic entry watcher is running.
             (return-from el-constructor-let
               (el-bind-variables (list name) nil
                 (lambda () (el-constructor-let names environment slots body t)) t)))
            (t (push name dynamic))))
    (if dynamic
        (el-bind-inspected-let (nreverse dynamic) initial (lambda () (funcall body environment slots)))
        (funcall body environment slots))))

(defun el-hir-constructor-spread (child items environment and-p previous)
  ;; A trailing empty splice leaves the preceding value intact.
  ;; Only an entirely empty AND returns T by default.
  (let* ((cursor (gensym)) (result (gensym))
         (local (miricl-compiler::hir-bind-value cursor items nil nil)))
    (setq local (miricl-compiler::hir-bind-value result (or previous (el-hir-constant and-p)) local nil))
    (flet ((read-slot (name) (miricl-compiler::hir-read-variable name local)))
      (el-hir-while
       (lambda ()
         (el-hir-branch (if and-p (read-slot result) (el-hir-call 'null (read-slot result)))
                        (lambda () (read-slot cursor)) (lambda () (el-hir-constant nil))))
       (lambda ()
         (let ((tail (read-slot cursor)))
           (miricl-compiler::hir-write-variable
            result (el-hir-constructor child (el-hir-call 'car tail) environment) local)
           (miricl-compiler::hir-write-variable cursor (el-hir-call 'cdr tail) local))))
      (read-slot result))))

(defun el-hir-constructor (pattern slots environment)
  (cond ((eq pattern :literal) slots)
        ((eq pattern :reference) (el-hir-call 'el-constructor-read slots environment))
        ((symbolp pattern) (el-hir-call 'el-constructor-read (el-hir-constant pattern) environment))
        ((eq (second pattern) :lambda)
         (el-hir-call 'el-constructor-callback (el-hir-constructor-entry (fourth pattern))
                      slots environment))
        (t
         (let ((op (second pattern)) (children (cddr pattern)))
           (labels ((slot (i data) (el-hir-call 'svref data (el-hir-constant i)))
                    (emit (child i env data)
                      (el-hir-constructor child (slot i data) env))
                    (body (forms i env data)
                      (let (value)
                        (dolist (form forms (or value (el-hir-constant nil)))
                          (setq value (emit form i env data))
                          (incf i))))
                    (boolean-chain (forms i &optional previous)
                      (let* ((and-p (eq op :and)) (child (car forms))
                             (test (cond ((null forms) (el-hir-constant and-p))
                                         ((and (consp child) (eq (car child) :spread))
                                          (el-hir-constructor-spread (second child) (slot i slots)
                                                                     environment and-p previous))
                                         (t (emit child i environment slots)))))
                        (flet ((done () test) (more () (boolean-chain (cdr forms) (1+ i) test)))
                          (cond ((null (cdr forms)) test)
                                (and-p (el-hir-branch test #'more #'done))
                                (t (el-hir-branch test #'done #'more)))))))
             (el-hir-with-bindings
              (lambda ()
                (miricl-compiler::hir-bind-value
                 '*el-frames* (el-hir-call 'el-enter-form (slot 0 slots) environment
                                           (el-hir-constant nil)) nil '(*el-frames*))
                (case op
                  (:if (el-hir-branch (emit (first children) 1 environment slots)
                                      (lambda () (emit (second children) 2 environment slots))
                                      (lambda () (body (cddr children) 3 environment slots))))
                  (:progn (body children 1 environment slots))
                  ((:and :or) (boolean-chain children 1))
                  ((:let :let*)
                   (let* ((bindings (car children))
                          (init (and (consp bindings) (eq (car bindings) :initializer))))
                     (el-hir-call 'el-constructor-let
                                  (if init (el-hir-constant (list (second bindings))) (slot 1 slots))
                                  environment slots
                                  (el-hir-closure nil (list (gensym) (gensym))
                                    (lambda () (body (cdr children) 2 (el-hir-argument 0)
                                                     (el-hir-argument 1))))
                                  (el-hir-constant (eq op :let*))
                                  (if init (el-hir-call 'list (emit (third bindings) 1 environment slots))
                                      (el-hir-constant nil)))))
                  (otherwise
                   (apply #'el-hir-call 'el-invoke-in-frame
                          (el-hir-call 'el-function (el-hir-constant (first pattern)))
                          (loop for arg in children for i from 1
                                collect (emit arg i environment slots))))))))))))

(defun el-invoke-constructor (function pattern body inspect &rest args)
  ;; The resolved function and the exact operands are still authoritative.
  ;; Only the matching EVAL can use this file's factory.
  (let ((*el-eval-factory* (list (car args) pattern body)))
    (if inspect (apply #'el-invoke-in-frame function args) (apply function args))))

(defun el-hir-constructor-entry (pattern)
  (el-hir-closure nil (list (gensym) (gensym))
    (lambda () (el-hir-constructor pattern (el-hir-argument 0) (el-hir-argument 1)))))

(defun el-constructor-body-pattern (operand)
  (catch 'el-decline-constructor
    (let* ((seen (make-hash-table :test 'eq))
           (shape (el-constructor-shape operand seen))
           (expression (if (and (el-guest-form-p shape "function")
                                (eql (el-constructor-length shape) 2))
                           (second shape) shape)))
      (when (and (or (el-guest-form-p expression "defun")
                     (el-guest-form-p expression "defsubst")
                     (el-guest-form-p expression "lambda"))
                 (el-constructor-length expression))
        (el-constructor-pattern (car (last expression)) seen)))))

(defun el-hir-eval-factory (operand function operands)
  (let* ((expansion (and *el-file-eval-pattern* (funcall *el-file-eval-pattern* operand)))
         (pattern (or expansion (el-constructor-body-pattern operand))))
    ;; The common native call entry already handles a flat ordinary call.
    (when (and (consp pattern) (or (second pattern) (some #'consp (cddr pattern))))
      (apply #'el-hir-call 'el-invoke-constructor function
             (el-hir-constant (if expansion (cons :expansion pattern) pattern))
             (el-hir-constructor-entry pattern)
             (el-hir-constant *el-inspect-source*) operands))))

(defun el-file-list-value (operand)
  ;; A list shape is a hint for finding literal callbacks only. Never
  ;; substitute it for the value produced by the live constructor.
  (multiple-value-bind (value known) (miricl-compiler::hir-primary-constant operand)
    (if (or known (not *el-file-lists*)) value
        (gethash operand *el-file-lists* :unknown))))

(defun el-note-file-list (result candidate operands)
  (let ((name (car (gethash candidate *el-primitives*))))
    (cond ((eq name (el-intern-literal "list"))
           (setf (gethash result *el-file-lists*) (mapcar #'el-file-list-value operands)))
          ((and (eq name (el-intern-literal "cons")) (= (length operands) 2))
           (let ((tail (el-file-list-value (second operands))))
             (setf (gethash result *el-file-lists*)
                   (cons (el-file-list-value (first operands))
                         (if (eq tail :unknown) (list :unknown) tail))))))))

(defun el-lower-call (form environment candidate sequence)
  ;; Resolve the operator before evaluating arguments. An argument can
  ;; redefine it, but only a later call will observe that change.
  ;; A file compiler resolves macros in the build environment. A remaining
  ;; forward reference is a function call, even if its binding is installed
  ;; later. Only interactive code can wait for an unknown macro definition.
  (when (and (not (or *el-compiling-library* *el-file-expander*))
             (or (symbolp (car form)) (el-symbol-with-pos-p (car form)))
             (not (eq (el-remove-pos (car form)) *el-current-function*))
             (not candidate)
             (miricl-compiler::hir-function-parent miricl-compiler::*hir-function*))
    (return-from el-lower-call (el-lower-late-call form environment)))
  ;; The build-time binding only selects a resolver. It looks up the
  ;; actual callable in the target image at each invocation. No primitive
  ;; object or assumption about a future definition escapes into the HIR.
  (let* ((operator (car form))
         (args (cdr form))
         (function
           (cond ((or (symbolp operator) (el-symbol-with-pos-p operator))
                  (el-hir-call
                   (cond ((and args (null (cdr args)) (gethash candidate *el-unary-entries*))
                          'el-unary-function)
                         ((and (cdr args) (null (cddr args)) (gethash candidate *el-binary-entries*))
                          'el-binary-function)
                         (t 'el-function))
                   (el-hir-constant operator)))
                 ((functionp operator) (el-hir-constant operator))
                 ((el-guest-form-p operator "lambda") (el-lower operator environment))
                 (t (el-signal "invalid-function" (list operator))))))
    ;; Collect only while lowering a documented menu operand. Record
    ;; constructor results after expansion, without repeating any work.
    (let* ((consumer (and *el-file-commands* candidate (gethash candidate *el-command-consumers*)))
           (menu (and consumer (not (eq (second consumer) :callback))
                      (nthcdr (1- (third consumer)) args)))
           (lists (when menu (make-hash-table :test 'eq)))
           (operands (loop for tail on args
                           collect (if (eq tail menu)
                                       (let ((*el-file-lists* lists)) (el-lower (car tail) environment sequence))
                                       (el-lower (car tail) environment sequence)))))
      (when consumer
        (let ((*el-file-lists* lists)) (funcall *el-file-commands* consumer function operands)))
      (let ((result (or (and (eq operator (el-intern-literal "eval")) (eq *el-evaluation-mode* :native)
                             (not miricl-compiler::*hir-debug-info-enabled*)
                             args (null (cddr args)) (el-hir-eval-factory (car args) function operands))
                        (if *el-inspect-source*
                            (apply #'el-hir-call 'el-invoke-in-frame function operands)
                            (el-hir-invoke function operands)))))
        (when (and *el-file-lists* candidate) (el-note-file-list result candidate operands))
        result))))

(defun el-self-evaluating-p (form)
  (if (symbolp form)
      (or (null form) (eq form t) (el-keyword-p form))
      ;; Evaluating a positioned name reads its bare symbol's value,
      ;; even for T and keywords. Quoted occurrences retain the wrapper.
      (and (atom form) (not (el-symbol-with-pos-p form)))))

(defun el-check-positioned-operator (operator)
  (unless (el-positions-enabled-p) (el-signal "invalid-function" (list operator))))

(defun el-lower-expanded (form environment &optional (sequence t))
  ;; Only evaluated source needs the unevaluated operands and caller's
  ;; lexical environment. Ordinary library calls keep their direct ABI.
  (if (and *el-inspect-source* (consp form)
           (not (member (el-operator (car form))
                        '(:quote :function :lambda :declare :interactive :defun :defsubst :defmacro))))
      (progn
        (el-list-length form)
        (el-hir-with-bindings
         (lambda ()
           (miricl-compiler::hir-bind-value
            '*el-frames*
            (el-hir-call 'el-enter-form (el-hir-constant (copy-list form))
                         (el-hir-frame-environment environment) (el-hir-constant *el-local-specials*))
            nil '(*el-frames*))
           (el-lower-expression form environment sequence))))
      (el-lower-expression form environment sequence)))

(defvar *el-source-strings* nil)

(defun el-source-string (value)
  ;; Preserve distinct literals in one read, including nested lambdas and
  ;; macro expansions. SOURCE is either the reader's T for a new literal
  ;; or its file-wide replacement when a macro emits it again.
  ;; EVAL and deferred bodies clear the source ranges. Inspected forms
  ;; can have ranges but must keep their original objects too.
  (let* ((strings (car *el-source-strings*)) (pool (cdr *el-source-strings*))
         (source (and pool (stringp value) *el-source-ranges* (not *el-inspect-source*)
                      (eq value (el-string-data value))
                      (or (gethash value pool) (eq (gethash value strings) t)))))
    (if source
        (let ((key (sxhash value)) (runs (el-string-runs value)))
          ;; Earlier forms have run. Compare the current text and properties.
          (or (loop for other in (gethash key pool)
                    for props = (el-string-runs other)
                    when (and (eq other (el-string-data other))
                              (string= value other)
                              (= (length runs) (length props))
                              (loop for a in runs for b in props
                                    always (and (= (car a) (car b))
                                                (el-same-properties-p (cdr a) (cdr b)))))
                    ;; Each earlier representative is available once per read.
                    return (cond ((eq source other) other)
                                 ((or (not (eq source t)) (gethash other strings)) value)
                                 (t (setf (gethash other strings) :used
                                          (gethash value pool) other))))
              (progn (when (eq source t) (push value (gethash key pool))) value)))
        value)))

(defun el-lower-expression (form environment &optional (sequence t))
  (cond
    ((el-self-evaluating-p form) (el-hir-constant (el-source-string form)))
    ((symbolp form) (el-hir-variable (el-check-symbol form) environment))
    ((atom form)
     (el-hir-branch (el-hir-call 'el-positions-enabled-p)
                    (lambda () (el-hir-variable (el-bare-symbol form) environment))
                    (lambda () (el-hir-constant form))))
    (t
     (el-list-length form)
     ;; A child macro can destructively change the parent after validation.
     ;; Snapshot just the list we traverse. Keep original operands for
     ;; source locations, cycle checks, quoted data and deferred definitions.
     (let* (op candidate
            (form (case (multiple-value-setq (op candidate) (el-operator (el-remove-pos (car form))))
                    ((:quote :function :lambda :defun :defsubst :defmacro) form)
                    (otherwise (copy-list form))))
            (args (cdr form)))
       ;; Ordinary calls already resolve their original designator at
       ;; invocation. Special operators have no such runtime lookup.
       (when (and op (el-symbol-with-pos-p (car form)))
         (el-hir-call 'el-check-positioned-operator (el-hir-constant (car form))))
       (case op
         (:quote (el-arity form 1 1) (el-hir-constant (first args)))
         (:function
          (el-arity form 1 1)
          (if (el-guest-form-p (first args) "lambda")
              ;; The upstream lambda macro expands to (function (lambda ...)).
              ;; Its operand is a lambda expression, not a second macro call.
              (progn
                (el-arity (first args) 1)
                (el-lower-lambda nil (second (first args)) (cddr (first args)) environment))
              (el-hir-constant (first args))))
         (:lambda
          (el-arity form 1)
          (el-lower-lambda nil (first args) (rest args) environment))
         ((:declare :interactive) (el-hir-constant nil))
         ((:progn :eval-when-compile :eval-and-compile)
          (if sequence (el-lower-progn args environment) (el-body args environment)))
         ((:prog1 :prog2)
          (el-arity form (if (eq op :prog1) 1 2))
          (when (eq op :prog2) (el-lower (pop args) environment sequence))
          (prog1 (el-lower (pop args) environment sequence)
            (when args (if sequence (el-lower-progn args environment) (el-body args environment)))))
         (:if
          (el-arity form 2)
          (el-hir-branch (el-lower (first args) environment sequence)
                         (lambda () (el-lower (second args) environment))
                         (lambda () (el-body (cddr args) environment))))
         (:cond (el-lower-cond args environment))
         ((:and :or) (el-lower-boolean args environment (eq op :and)))
         (:while
          (el-arity form 1)
          ;; A compile-time loop may create several distinct callbacks.
          (let ((*el-literal-initializer* nil))
            (el-hir-while (lambda () (el-lower (first args) environment sequence))
                          (lambda () (el-body (rest args) environment)))))
         ((:let :let*) (el-lower-let form environment (eq op :let*)))
         (:setq
          (let ((value nil))
            (loop while args do
              (let ((name (pop args)))
                (unless args
                  (el-signal "wrong-number-of-arguments" (list (car form) (length (cdr form)))))
                (let ((rhs (el-lower (pop args) environment sequence)))
                  (setq value (el-hir-variable (el-check-symbol (el-hir-name name)) environment rhs)))))
            (or value (el-hir-constant nil))))
         ((:defun :defsubst :defmacro)
          (el-lower-defun form environment (if (eq op :defsubst) :defun op)))
         ((:defvar :defconst) (el-lower-defvar form environment op))
         (:catch
          (el-arity form 1)
          (el-hir-call 'el-catch (el-lower (first args) environment)
                       (el-hir-closure nil nil (lambda () (el-body (rest args) environment)))))
         (:unwind-protect
          (el-arity form 1)
          (el-hir-unwind-protect
           (el-hir-closure nil nil (lambda () (el-lower (first args) environment)))
           (el-hir-closure nil nil (lambda () (el-body (rest args) environment)))))
         ((:condition-case :condition-case-unless-debug) (el-lower-condition-case form environment))
         (otherwise
          ;; An editor special form expands directly into HIR. Its private
          ;; state has no guest binding or synthetic invocation frame.
          (if (and op (el-special-form-p candidate) (el-special-form-expander candidate))
              (funcall (el-special-form-expander candidate) op args environment)
              (el-lower-call form environment candidate sequence))))))))

(defun el-form-range (form)
  (or (and *el-source-ranges* (gethash form *el-source-ranges*)) *el-current-range*))

(defun el-lower (form environment &optional sequence)
  ;; Only pass SEQUENCE through operands that must run before the next
  ;; sibling. A branch, skipped initializer or nonlocal exit can bypass
  ;; some or all of a nested PROGN.
  (if (atom form)
      (el-lower-expanded form environment)
      (let* ((head (car form))
             (expanded (if *el-file-expander* (funcall *el-file-expander* form)
                           (el-macroexpand form nil t)))
             (*el-current-range* (el-form-range form)))
        (when (and *el-source-context* (not (eq form expanded)))
          (push (cons form expanded) (car *el-source-context*)))
        (when (and (not (eq form expanded)) (el-symbol-with-pos-p head))
          (el-hir-call 'el-check-positioned-operator (el-hir-constant head)))
        (when (member form *el-lowering-path* :test #'eq)
          (el-signal "circular-list" (list form)))
        (let ((*el-lowering-path* (cons form *el-lowering-path*)))
          (el-hir-at-source form environment (lambda () (el-lower-expanded expanded environment sequence)))))))

(defun el-form-unit (expanded debug pending)
  (el-hir-unit
   (mapcar #'cdr *el-eval-bindings*)
   (lambda ()
     (let ((environment (el-bind-eval-cells)))
       (el-hir-at-source expanded environment
                         (lambda () (if pending (el-lower-expression expanded environment)
                                        (el-lower-expanded expanded environment))))))
   debug))

(defun el-compile-form (expanded debug &optional pending)
  (miricl-compiler:emit-hir-code (el-form-unit expanded debug pending)))

(defun el-make-deferred-template ()
  ;; One native APPLY per source load. Its transient location markers
  ;; keep the Elisp call visible to the debugger even at DEBUG 0.
  (let ((miricl-compiler::*hir-transient-locations* t))
    (multiple-value-bind (bytes literals debug)
        (miricl-compiler:emit-native-module
         (el-hir-unit '(fn args)
                      (lambda () (el-hir-call 'apply (el-hir-argument 0) (el-hir-argument 1)))
                      nil))
      (when (and debug (svref debug 3) (svref (svref debug 3) 0))
        (multiple-value-bind (fn native) (miricl-compiler::compiler-primitive 17 bytes literals 'submission)
          (when native (cons (miricl-compiler::compiler-primitive 30 fn 2) debug)))))))

(defun el-deferred-entry (site)
  ;; Keep the executable and marker numbers. Attach a fresh validated
  ;; map to a private entry before any lookup can signal or reenter.
  (when (eq *el-deferred-template* :fresh)
    (setq *el-deferred-template* (el-make-deferred-template)))
  (when *el-deferred-template*
    (let* ((debug (copy-seq (cdr *el-deferred-template*)))
           (maps (copy-seq (svref debug 3)))
           (map (svref maps 0)) (count (svref map 3)))
      (setf (svref maps 0)
            (miricl-compiler::pack-location-map (svref map 0) (make-array count :initial-element site)
                                                count nil nil)
            (svref debug 3) maps)
      (miricl-compiler::compiler-primitive 34 (car *el-deferred-template*) debug 0))))

(defun el-deferred-invocation (invoke resolver child)
  ;; A single operand receives the preceding call's primary result.
  ;; Keep the literal objects and reserve that slot in a fresh argument list.
  (multiple-value-bind (name inputs lookup) (el-hir-invocation invoke)
    (when (and name (eq lookup resolver)
               (eq (miricl-compiler::hir-instruction-origin invoke)
                   (miricl-compiler::hir-instruction-origin resolver)))
      (let ((args (copy-list inputs)) slot)
        (loop for tail on args for input = (car tail) do
          (cond ((el-hir-origin input :constant)
                 (setf (car tail) (miricl-compiler::hir-primary-constant input)))
                ((and (not slot) (eq child (el-hir-call-origin input)))
                 (setq slot tail)
                 (setf (car slot) nil))
                (t (return-from el-deferred-invocation nil))))
        (when slot (list (el-hir-operation resolver) name args slot resolver))))))

(defun el-deferred-entries (description defer calls)
  ;; The resolver and its invocation share a source location. Generated
  ;; operands often share their enclosing call's location too.
  (let (previous entry)
    (flet ((prepare (op)
             (let ((origin (miricl-compiler::hir-instruction-origin op)))
               (when (and origin (not (miricl-compiler::hir-location-p origin)))
                 (return-from el-deferred-entries nil))
               (unless (and entry (or (eq previous origin)
                                      (and previous origin
                                           (miricl-compiler::adjacent-location-p
                                            (cddr previous) (cddr origin)))))
                 (setq previous origin entry (if origin (el-deferred-entry (cddr origin)) #'apply))
                 (unless entry (return-from el-deferred-entries nil)))
               entry)))
      (dolist (call calls) (setf (fifth call) (prepare (fifth call))))
      (list description (prepare defer) calls))))

(defun el-deferred-call-plan (unit)
  ;; Only the fresh, private nullary submission from EL-FORM-UNIT.
  ;; Match all effects in order, from the outermost operator lookup
  ;; through one deferred definition and back out through its callers.
  (let* ((functions (miricl-compiler:hir-unit-functions unit))
         (root (first functions))
         (block (miricl-compiler::hir-function-entry root))
         (body (miricl-compiler::hir-block-instructions block))
         (end (miricl-compiler::hir-block-terminator block))
         (check (first body))
         reference resolvers description defer child calls)
    (unless (and (null (cdr functions)) (null (miricl-compiler::hir-function-parameters root))
                 (< (miricl-compiler::hir-function-debug-level root) 2)
                 (null (cdr (miricl-compiler::hir-function-blocks root)))
                 (eq (el-hir-operation check) :check-arguments)
                 (equal (miricl-compiler::hir-instruction-attributes check) '(0 0))
                 (eq (el-hir-operation end) :return))
      (return-from el-deferred-call-plan nil))
    (dolist (op (cdr body))
      (let ((opcode (miricl-compiler::hir-instruction-opcode op)))
        ;; Never move a function reference across another lookup or call.
        (when (and reference (not (eq opcode :call))) (return-from el-deferred-call-plan nil))
        (case opcode
          ((:constant :primary :values))
          (:function-reference (setq reference op))
          (:call
           (unless (and (null (miricl-compiler::hir-instruction-attributes op))
                        (eq reference (el-hir-origin (second (miricl-compiler::hir-instruction-inputs op))
                                                     :function-reference)))
             (return-from el-deferred-call-plan nil))
           (cond (child
                  (let ((call (and (not reference) (el-deferred-invocation op (pop resolvers) child))))
                    (unless call (return-from el-deferred-call-plan nil))
                    (push call calls)
                    (setq child op)))
                 ((eq (el-hir-operation op) 'el-defer-definition)
                  (let ((args (el-hir-call-args op)))
                    (unless (and (null (cdr args)) (el-hir-origin (car args) :constant))
                      (return-from el-deferred-call-plan nil))
                    (setq description (miricl-compiler::hir-primary-constant (car args)) defer op child op)))
                 (t (push op resolvers)))
           (setq reference nil))
          (t (return-from el-deferred-call-plan nil)))))
    (let* ((result (el-hir-origin (miricl-compiler::hir-forwarded-result end) :values))
           (inputs (and result (miricl-compiler::hir-instruction-inputs result))))
      (when (and child (not reference) (not resolvers) (null (cdr inputs))
                 (eq child (el-hir-call-origin (car inputs))))
        (el-deferred-entries description defer calls)))))

(defun el-invoke-deferred (plan)
  ;; Resolve before evaluating operands. An inner call can replace an
  ;; outer binding. Once resolution starts there is no fallback or retry.
  (destructuring-bind (description entry calls) plan
    (dolist (call calls)
      (setf (car call) (funcall (fifth call) (first call) (list (second call)))))
    (let ((value (funcall entry 'el-defer-definition (list description))))
      (loop for (fn nil args slot invoke) in (nreverse calls) do
        (setf (car slot) value)
        (setq value (funcall invoke fn args)))
      value)))

(defun el-literal-form-p (form)
  ;; FUNCTION of a lambda still has to construct a closure in this
  ;; environment. An existing function object is already the value.
  (or (el-self-evaluating-p form)
      (and (consp form) (consp (cdr form)) (null (cddr form))
           (not (el-symbol-with-pos-p (car form)))
           (case (el-operator (car form))
             (:quote t)
             (:function (not (el-guest-form-p (second form) "lambda")))))))

(defun el-literal-value (form)
  (if (consp form) (second form) form))

(defun el-ordinary-call-p (operator)
  ;; An unresolved operator can still become a macro. Leave it to
  ;; el-lower-late-call. Do not load an autoload to decide eligibility.
  (multiple-value-bind (op fn) (el-operator operator)
    (and (not op)
         (or (functionp fn)
             (and (el-autoload-p fn) (not (el-macro-autoload-p fn)) (not (fifth fn)))))))

(defun el-native-parameter-entry (parameters names invoke &optional captures)
  (let* ((lexical *el-lexical*)
         (rest (position '&rest (remove '&optional parameters)))
         (count (length names))
         (minimum (or (position '&optional parameters) rest count)))
    (lambda (&rest args)
      (let ((n (length args)))
        (unless (and (>= n minimum) (or rest (<= n count)))
          (el-arity-error (el-intern "lambda") args (unless lexical names))))
      (let ((inputs (make-array count)))
        (dotimes (index count)
          (setf (svref inputs index) (if (eql index rest) (copy-list args) (pop args))))
        (if (or lexical (null names))
            (let ((environment (when lexical (list t))))
              (loop for name in names for value across inputs do
                (push (el-frame-binding name value nil) environment))
              (funcall invoke (or captures inputs) environment))
            (el-bind-variables names (coerce inputs 'list)
                               (lambda () (funcall invoke (or captures inputs) nil)) t))))))

(defun el-native-call-entry (form parameters)
  ;; A closed lambda can pass literals, its own arguments and live variable
  ;; values to one ordinary function. Capture the literal objects and slot
  ;; numbers privately, without retaining executable syntax in the entry.
  (unless (and (consp form) (or (el-symbol-p (car form)) (functionp (car form))))
    (return-from el-native-call-entry nil))
  (unless (el-ordinary-call-p (car form)) (return-from el-native-call-entry nil))
  (let* ((operator (car form))
         (template (make-array (el-list-length (cdr form))))
         (lexical *el-lexical*)
         (names (remove '&rest (remove '&optional parameters)))
         copies reads)
    (loop for arg in (cdr form) for index from 0 do
      (cond ((el-literal-form-p arg)
             (setf (svref template index) (el-literal-value arg)))
            ((symbolp arg)
             (el-check-symbol arg)
             ;; Repeated names shadow earlier parameters.
             (let ((slot (and lexical (position arg names :from-end t))))
               (if slot (push (cons index slot) copies)
                   (push (cons index arg) reads))))
            (t (return-from el-native-call-entry nil))))
    (setq reads (nreverse reads))
    (flet ((invoke (inputs environment)
             ;; Resolve before the first read, even if a variable is void.
             ;; A recursive call and a callee returning its arguments must
             ;; each see fresh storage.
             (let ((fn (el-function operator)) (args (copy-seq template)))
               (loop for (to . from) in copies do (setf (svref args to) (svref inputs from)))
               (loop for (to . name) in reads do (setf (svref args to) (el-value name)))
               (el-evaluated-call operator fn (coerce args 'list) environment))))
      (values (el-native-parameter-entry parameters names #'invoke)
              (el-call-result-description operator (length template))))))

(defun el-constructor-callback (entry slots environment)
  ;; A nullary lambda over the single lexical temporary. Share its cell
  ;; with the surrounding LET* and retain the actual source for reflection.
  (let ((env (list (car environment))))
    (el-note-open-lambda
     (el-native-parameter-entry nil nil
       (lambda (inputs caller)
         (declare (ignore inputs caller))
         (funcall entry (svref slots 2) env)))
     nil env (cddr (svref slots 0)) (el-lambda-description nil nil nil nil nil nil))))

(defun el-native-command-expansion (form environment)
  ;; A new macro sees syntax and the command's dialect. Run its expansion
  ;; after restoring lexical-binding. Never cache a previous definition.
  (let* ((*el-evaluation-mode* :native) (*el-lexical* (not (null environment)))
         (*el-current-function* nil) (*el-local-specials* nil) (*el-open-bindings* nil)
         (*el-current-range* nil) (*el-source-file* nil) (*el-source-ranges* nil)
         (*el-lowering-path* nil) (*el-eval-factory* nil)
         (cells (remove-if-not #'consp environment))
         (*el-eval-bindings* (loop for (name) in cells collect (cons name (gensym))))
         (key (el-intern-literal "lexical-binding"))
         (expanded (progv (list key) (list (el-binding-value key *el-lexical*))
                     (el-macroexpand form nil t))))
    (el-run-expanded form expanded cells nil t :pending)))

(defun el-check-primitive-arity (operator fn count)
  ;; A primitive checks arity before even a bare variable can signal.
  (let ((signature (gethash fn *el-primitives*)))
    (when (and signature (not (gethash fn *el-list-entries*))
               (not (case count
                      (1 (gethash fn *el-unary-entries*))
                      (2 (gethash fn *el-binary-entries*)))))
      (let ((arity (el-argument-arity fn (cdr signature))))
        (when (or (< count (car arity)) (and (integerp (cdr arity)) (> count (cdr arity))))
          (el-signal "wrong-number-of-arguments" (list operator count))))))
  fn)

(defun el-native-command-target (operator count)
  ;; A replacement macro needs its unevaluated operands.
  (multiple-value-bind (op fn) (el-operator operator)
    (unless (functionp fn)
      ;; An after-load hook can change the kind of the definition.
      ;; Retry with the original designator before touching any operand.
      (when (el-autoload-p fn)
        (el-load-autoload (el-check-symbol operator) fn)
        (return-from el-native-command-target (el-native-command-target operator count)))
      (when (or op (el-guest-form-p fn "macro"))
        (return-from el-native-command-target (values nil op)))
      (setq fn (el-function operator)))
    (el-check-primitive-arity operator fn count)))

(defun el-native-literal-assignment (form parameters)
  ;; Recheck even a SETQ alias at invocation. If it became an ordinary
  ;; function, its first argument now reads the binding instead of setting it.
  (when (and (consp form) (symbolp (car form)) (eq (el-operator (car form)) :setq)
             (eql (el-constructor-length form) 3)
             (symbolp (second form)) (el-self-evaluating-p (third form)))
    (let ((operator (car form)) (target (second form)) (value (third form)) (pending (copy-list form)))
      (el-native-parameter-entry
       parameters (remove '&rest (remove '&optional parameters))
       (lambda (inputs environment)
         (declare (ignore inputs))
         (let ((*el-frames* (el-enter-form pending environment nil))
               (cell (loop for cell in environment
                           when (and (consp cell) (eq target (car cell))) return cell)))
           (multiple-value-bind (fn op) (el-native-command-target operator 2)
             (cond ((eq op :setq)
                    (if cell (el-write-eval-cell cell value) (el-set target value)))
                   (fn (el-invoke-in-frame fn (if cell (el-read-eval-cell cell) (el-value target)) value))
                   (t (el-native-command-expansion pending environment))))))))))

(defun el-native-command-call (form)
  ;; Two fixed entries for a closed command. Call F on constants, or
  ;; call G on that result. Resolve G before F. An unbound F might still
  ;; become a macro, so its operands must be self-evaluating.
  (when (and (consp form) (or (symbolp (car form)) (functionp (car form)))
             (not (eq (car form) (el-intern-literal "`"))))
    (let* ((size (el-constructor-length form))
           (parent (and (eql size 2) (consp (second form))
                        (el-ordinary-call-p (car form)) (car form)))
           (child (if parent (second form) form))
           (operator (car child)))
      (when (and size operator (or (symbolp operator) (functionp operator))
                 (not (eq operator (el-intern-literal "`")))
                 (or (and parent (el-ordinary-call-p operator))
                     (multiple-value-bind (op fn) (el-operator operator)
                       (not (or op fn))))
                 (el-constructor-length child) (every #'el-self-evaluating-p (cdr child)))
        (let ((syntax (copy-list child)) (count (length (cdr child)))
              (pending (when parent (copy-list form))))
          (flet ((call (environment)
                   ;; A void function or wrong arity is observable before
                   ;; the pending child frame becomes a function call.
                   (let* ((*el-frames* (el-enter-form syntax environment nil))
                          (fn (el-native-command-target operator count)))
                     (if fn (el-apply-in-frame fn (copy-list (cdr syntax)))
                         (el-native-command-expansion syntax environment)))))
            (el-native-parameter-entry
             nil nil
             (lambda (inputs environment)
               (declare (ignore inputs))
               (if (null parent) (call environment)
                   (let* ((*el-frames* (el-enter-form pending environment nil))
                          (fn (el-native-command-target parent 1)))
                     (if fn (el-invoke-in-frame fn (call environment))
                         (el-native-command-expansion pending environment))))))))))))

(defun el-register-command (function consumer body entry saved)
  ;; Check the actual target selected before the operands ran. A filter
  ;; may convert the same callback long after the call returns.
  (when (eq consumer (car (gethash function *el-command-consumers*)))
    (unless *el-command-entries*
      (setq *el-command-entries* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
    (setf (gethash body *el-command-entries*) (cons entry saved))))

(defun el-register-eval (form entry saved)
  ;; EVAL entries accept live cells and are distinct from menu commands.
  (unless *el-eval-entries*
    (setq *el-eval-entries* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
  (setf (gethash form *el-eval-entries*) (cons entry saved)))

(defun el-dynamic-operator (name)
  ;; Ordinary calls resolve their callee at invocation. Follow aliases
  ;; both to a macro and to its expander, as EVAL does. Checking an
  ;; unused branch must not load a file or signal an indirection error.
  (handler-case
      (multiple-value-bind (op fn) (el-operator name)
        (cond (op op)
              ((el-guest-form-p fn "macro")
               (let ((expander (el-indirect (cdr fn))))
                 (if (functionp expander) expander :unknown)))
              ((el-macro-autoload-p fn) :unknown)))
    (elisp-error () :unknown)))

(defun el-register-closed-eval (form lexical entry saved operators)
  ;; The file codec can share a literal across callers using different
  ;; dialects. Keep each compiled body under its own EVAL convention.
  (let ((entries (if lexical *el-lexical-eval-entries* *el-dynamic-eval-entries*))
        (guards (loop for name in operators collect (cons name (el-dynamic-operator name)))))
    (unless entries
      (setq entries (miricl-js:make-weak-hash-table :test 'eq :weakness :key))
      (if lexical (setq *el-lexical-eval-entries* entries)
          (setq *el-dynamic-eval-entries* entries)))
    (setf (gethash form entries) (cons (cons entry guards) saved))))

(defun el-register-dynamic-constructor (pattern entry)
  ;; A quoted lambda constructed by a library can reach either EVAL
  ;; or FUNCALL, long after the producer returns.
  (pushnew (list nil pattern entry) *el-dynamic-constructors* :key #'second :test #'equal))

(defun el-command-target (operator count)
  (multiple-value-bind (fn op) (el-native-command-target operator count)
    (or fn op)))

(defun el-saved-form (body entries)
  ;; The file codec can coalesce equal conses. Each row keeps the two
  ;; original edges separately, even across a save and restore.
  (let ((site (and entries (gethash body entries))))
    (when (and site (loop for row in (cdr site) for object = (svref row 0)
                          always (and (el-object-eq (car object) (svref row 1))
                                      (el-object-eq (cdr object) (svref row 2)))))
      (car site))))

(defun el-saved-command (body)
  (el-saved-form body *el-command-entries*))

(defun el-saved-closed-eval (form lexical)
  (unless (or *el-eval-bindings* *el-local-specials*)
    (let ((site (el-saved-form form (if lexical *el-lexical-eval-entries* *el-dynamic-eval-entries*))))
      (when (and site (loop for (name . old) in (cdr site)
                            always (and (not (eq old :unknown)) (eq old (el-dynamic-operator name)))))
        (car site)))))

(defun el-native-call-lambda (form factory)
  ;; GNU lambda expands to FUNCTION. Its argument is a lambda expression,
  ;; never another macro call. Standalone miriel also has a bootstrap LAMBDA.
  (let ((expression (and (consp form)
                         (case (el-operator (car form))
                           (:function (and (consp (cdr form)) (null (cddr form))
                                           (el-guest-form-p (second form) "lambda") (second form)))
                           (:lambda form)))))
    (when expression
      (el-arity expression 1)
      (let* ((arguments (second expression))
             (parameters (el-lambda-parameters arguments :invalid t))
             (forms (cddr expression)))
        (unless (or (eq parameters :invalid) (el-guest-form-p (car forms) ":documentation"))
          (multiple-value-bind (body doc interactive declarations) (el-lambda-header forms)
            (when (and (consp body) (null (cdr body))
                       (or (null (second interactive)) (el-string-p (second interactive))))
              (let ((form (car body)) description)
                (flet ((constructor (item)
                         (catch 'el-decline-constructor
                           (let* ((pattern (second item))
                                  (slots (el-constructor-captures pattern form)))
                             (setq description (el-constructor-result-description pattern slots))
                             (el-native-parameter-entry parameters (remove '&rest (remove '&optional parameters))
                                                        (third item) slots)))))
                  (let ((entry (or (and *el-command-entries* *el-lexical* (null arguments)
                                        (null doc) (null declarations) interactive (null (cdr interactive))
                                        (el-saved-command form))
                                   (multiple-value-bind (fn result) (el-native-call-entry form parameters)
                                     (setq description result)
                                     fn)
                                   (and factory (constructor factory))
                                   (and (not *el-lexical*) (null parameters) (consp form)
                                        (loop for item in *el-dynamic-constructors*
                                              thereis (and (eq (car form) (car (second item)))
                                                           (constructor item))))
                                   (el-native-literal-assignment form parameters)
                                   (and (null parameters) (el-native-command-call form)))))
                    (when entry
                      (let ((info (el-lambda-description nil arguments doc interactive declarations
                                                         (some #'el-symbol-with-pos-p arguments))))
                        (when description (setf (getf info :result-description) description))
                        (el-note-open-lambda entry doc (when *el-lexical* (list t)) body info)))))))))))))

(defun el-native-choice-p (form)
  ;; A closed EVAL can select literal data with a live variable, e.g.
  ;; conditional help strings, also inside an ordinary call. Require the
  ;; actual IF operator and self-evaluating arms. Never expand either arm.
  (and (consp form) (eq (car form) (el-intern-literal "if"))
       (eql (el-constructor-length form) 4) (symbolp (second form))
       (el-self-evaluating-p (third form)) (el-self-evaluating-p (fourth form))
       (eq (el-operator (car form)) :if)))

(defun el-native-choice-value (form)
  (let ((*el-frames* (el-enter-form form (when *el-lexical* '(t)) nil))
        (flag (second form)))
    (if (if (el-self-evaluating-p flag) flag (el-value (el-check-symbol flag)))
        (third form) (fourth form))))

(defun el-native-call-form (form op factory)
  ;; Only a closed lexical EVAL can use the generated LET* entry.
  ;; A mismatching expansion must not furnish a lambda body factory.
  (when (eq (car (second factory)) :expansion)
    (let ((slots (and *el-lexical*
                      (catch 'el-decline-constructor
                        (el-constructor-captures (cdr (second factory)) form (make-hash-table :test 'eq))))))
      (when slots
        (return-from el-native-call-form (values (funcall (third factory) slots (list t)) t))))
    (setq factory nil))
  ;; Accept a function value on its own or as a literal call operand,
  ;; e.g. the expansion of defun. Never expand any child speculatively.
  (cond ((and (eq op :if) (el-native-choice-p form))
         (values (el-native-choice-value form) t))
        ((member op '(:function :lambda))
         (let ((fn (el-native-call-lambda form factory)))
           (when fn (values fn t))))
        ((and factory (member op '(:defun :defsubst)))
         ;; Standalone miriel can still be using its bootstrap DEFUN.
         (el-arity form 2)
         (let* ((name (el-writable-symbol (second form)))
                (args (third form)) (body (cdddr form))
                (doc (when (and (el-string-p (car body)) (cdr body)) (car body)))
                (expr (list* (el-intern "lambda") args body))
                (fn (el-native-call-lambda (list (el-intern "function") expr) factory)))
           (when fn
             (el-fset name fn doc args)
             (values (el-record-definition name (el-definition-info name :defun args doc)) t))))
        ((and (not op) (or (el-symbol-p (car form)) (functionp (car form))))
         (let ((fn (el-indirect (car form))) args)
           (when (functionp fn)
             ;; EVAL with no lexical cells can pass live bindings alongside
             ;; constants. Check all operands before reading any binding.
             (let ((count (1- (el-list-length form))))
               (when (every (lambda (x) (or (symbolp x) (el-literal-form-p x) (el-native-choice-p x)))
                            (cdr form))
                 (let ((*el-frames* (el-enter-form form (when *el-lexical* '(t)) nil)))
                   (el-check-primitive-arity (car form) fn count)
                   (dolist (operand (cdr form))
                     (push (cond ((el-literal-form-p operand) (el-literal-value operand))
                                 ((symbolp operand) (el-value (el-check-symbol operand)))
                                 (t (el-native-choice-value operand)))
                           args))
                   (return-from el-native-call-form (values (el-apply-in-frame fn (nreverse args)) t)))))
             (dolist (operand (cdr form))
               (push (if (el-literal-form-p operand) (el-literal-value operand)
                         (or (el-native-call-lambda operand factory) (return-from el-native-call-form nil)))
                     args))
             (values (el-evaluated-call (car form) fn (nreverse args) (when *el-lexical* '(t))) t))))))

(defun el-run-form (form cells debug &optional inspect emit)
  (let ((*el-current-range* (el-form-range form)))
    (el-run-expanded form (el-macroexpand form nil t) cells debug inspect nil emit)))

(defun el-native-eval-expansion (form cells &optional pattern body)
  ;; A replacement macro inherits EVAL's validated bindings and special
  ;; declarations. Its pending frame must not re-enter the saved form.
  (let* ((expanded (el-macroexpand form nil t))
         (slots (and pattern (not cells) (not *el-local-specials*)
                     (catch 'el-decline-constructor (el-constructor-captures pattern expanded)))))
    (if slots (funcall body slots (el-eval-environment cells))
        (el-run-expanded form expanded cells nil t :pending))))

(defun el-eval-variable (name cells &optional (value nil write))
  ;; Match the first binding just as el-hir-variable does. Reflected
  ;; environments can pass accessors instead of plain symbol-value pairs.
  (let ((cell (loop for (key) in *el-eval-bindings* for cell in cells
                    when (eq key name) return cell)))
    (if cell
        (if write (el-write-eval-cell cell value) (el-read-eval-cell cell))
        (if write (el-set name value) (el-value name)))))

(defun el-eval-environment (cells)
  (when *el-lexical*
    (append *el-local-specials*
            (if cells
                (el-reflect-environment
                 (apply #'el-open-environment (reverse (mapcar #'car *el-eval-bindings*)) (reverse cells)))
                '(t)))))

(defun el-run-expanded (form expanded cells debug inspect &optional pending emit)
  (let* ((op (and (consp expanded) (el-operator (car expanded))))
         (native (and (not pending) (eq *el-evaluation-mode* :native) (not debug) (consp expanded)
                      (not *el-source-file*) (not *el-file-expander*) (not *el-compiling-library*)
                      (not *el-deferred-functions*)))
         (entry (and native
                     (or (el-saved-form expanded *el-eval-entries*)
                         (el-saved-closed-eval expanded *el-lexical*)))))
    (cond
      ;; Only the original, unmodified expression can use its file's
      ;; native entry. This includes the children of a saved PROGN.
      (entry (funcall entry cells))
      ;; Avoid compiling a one-use wrapper around a literal. Leave malformed
      ;; quotes to normal validation and retain source steps under the debugger.
      ((and (not debug) (el-literal-form-p expanded)) (el-literal-value expanded))
      ((and (not pending) (member op '(:progn :eval-and-compile :eval-when-compile)))
       ;; Top-level definitions take effect before expanding their siblings.
       (el-list-length expanded)
       (when (member expanded *el-lowering-path*) (el-signal "circular-list" (list expanded)))
       (let ((*el-lowering-path* (cons expanded *el-lowering-path*)) (value nil))
         (dolist (child (copy-list (cdr expanded)) value)
           (setq value (el-run-form child cells debug inspect emit)))))
      ;; File initializers include calls the interactive evaluator can run
      ;; directly. Pass EMIT only to siblings, never to nested loads or EVAL.
      (emit (funcall emit expanded))
      ;; A bare variable needs just the same lookup as el-hir-variable.
      ;; Explicit eval environments retain the first matching lexical cell.
      ((and (not debug) (atom expanded))
       (when (and (el-symbol-with-pos-p expanded) (not (el-positions-enabled-p)))
         (return-from el-run-expanded expanded))
       (el-eval-variable (el-check-symbol expanded) cells))
      ;; For example, defcustom evaluates (funcall (function CLOSURE)).
      ;; Invoke the current binding with the original objects, without
      ;; compiling a wrapper or expanding any operand speculatively.
      ((and (not debug) (not *el-file-expander*) (not op) (consp expanded)
            (or (el-symbol-p (car expanded)) (functionp (car expanded)))
            (el-list-length expanded) (every #'el-literal-form-p (cdr expanded)))
       (let ((args (mapcar #'el-literal-value (cdr expanded))))
         (if inspect
             (el-evaluated-call (car expanded) (el-function (car expanded)) args (el-eval-environment cells))
             (el-apply (car expanded) args))))
      (t
       ;; Other native call templates require a closed datum.
       (when (and native (not *el-eval-bindings*) (not *el-local-specials*))
         (multiple-value-bind (value handled)
             (el-native-call-form expanded op (and (eq form (car *el-eval-factory*)) *el-eval-factory*))
           (when handled (return-from el-run-expanded value))))
       ;; Lower once, including any operand macro effects. A closed
       ;; deferred definition need not compile a one-use submission.
       (let* ((plan nil)
              (code (let* ((*el-inspect-source* (and inspect (not *el-compiling-library*)
                                                      (not *el-deferred-functions*)))
                           (unit (el-form-unit expanded debug (and pending (eq form expanded)))))
                      (when (and *el-deferred-functions* *el-compiling-library* *el-source-file*
                                 *el-allow-compilation* (eq *el-evaluation-mode* :native)
                                 (not (or debug inspect pending cells *el-eval-bindings* *el-file-expander*)))
                        (setq plan (el-deferred-call-plan unit)))
                      (unless plan (miricl-compiler:emit-hir-code unit)))))
         (if plan (el-invoke-deferred plan) (values (apply (el-load-code code) cells))))))))

(defun eval-form (form &optional lexical)
  "Evaluate a guest datum. Non-nil LEXICAL selects lexical binding.
A cons specifies the lexical environment."
  (let ((*el-lexical* (not (null lexical)))
        (*el-local-specials* nil) (*el-eval-bindings* nil) (*el-open-bindings* nil)
        (*el-lowering-path* nil) (*el-current-range* nil)
        (*el-source-ranges* nil) (*el-source-file* nil) (cells nil))
    (when (consp lexical)
      (el-list-length lexical)
      (dolist (entry lexical)
        (if (el-symbol-p entry)
            (push (el-check-symbol entry) *el-local-specials*)
            (progn
              (unless (consp entry) (el-wrong-type "consp" entry))
              (push (cons (el-writable-symbol (car entry)) (gensym)) *el-eval-bindings*)
              (push (el-eval-cell entry) cells)))))
    ;; Advice delegates to EVAL with the component's exact interactive
    ;; form and environment. Its reader is already compiled with those
    ;; bindings. Keep the ordinary validation above for exposed cells.
    (dolist (info (car *el-interactive-readers*))
      (when (and (eq form (getf info :interactive-spec))
                 (eq lexical (getf info :env *el-void*))
                 (eq *el-lexical* (getf info :lexical)))
        (let ((*el-interactive-readers* nil))
          (return-from eval-form (funcall (getf info :interactive-entry))))))
    (setq *el-eval-bindings* (nreverse *el-eval-bindings*))
    (el-run-form form (nreverse cells) nil t)))

(defun el-eval-open-lambda (args body env doc iform)
  ;; PROGN keeps a leading string or list in BODY executable. The caller
  ;; already separated documentation and the interactive declaration.
  (let* ((*el-deferred-functions* nil)
         (forms (list (cons (el-intern "progn") body)))
         (compiled (and *el-compiling-library* (el-guest-form-p iform "interactive")))
         (form (list* (el-intern "lambda") args (if compiled (cons iform forms) forms)))
         (fn (eval-form (list (el-intern "function") form) env))
         (info (list :name nil :args args :doc nil :interactive iform
                     :mode *el-evaluation-mode* :lexical (not (null env)) :file *el-source-file*)))
    (let ((original (el-lambda-info fn)))
      (dolist (key '(:result-description :record-tags :context))
        (when (getf original key) (setf (getf info key) (getf original key))))
      (when (and compiled (getf original :interactive-entry))
        (setf (getf info :interactive-spec) (getf original :interactive-spec)
              (getf info :interactive-entry) (getf original :interactive-entry))))
    (el-note-open-lambda (el-compiled-body fn) doc env body info)))

(def-el "make-interpreted-closure" (args body env &optional doc iform)
  (unless (consp body) (el-wrong-type "consp" body))
  (el-list-length body)
  (el-list-length iform)
  (or (el-copy-open-lambda args body env doc iform)
      (el-eval-open-lambda args body env doc iform)))

(defun eval-source (source &key (mode :hir) (file "<repl>")
                             (lexical (and (stringp source) (source-lexical-p source (equal file "<repl>"))))
                             (start 0) (line 1) (column 1) revision debug include)
  "Read in order and execute HIR, returning the final Elisp value.
INCLUDE optionally selects raw top-level forms from a mixed library."
  (unless (and (stringp source) (stringp file) (member mode '(:hir :native))
               (member lexical '(nil t)) (member debug '(nil t))
               (typep start '(integer 0 *)) (typep line '(integer 1 *))
               (typep column '(integer 1 *)))
    (el-error "Invalid source, mode or source position"))
  (let ((*el-evaluation-mode* mode) (*el-lexical* lexical)
        (*el-deferred-template* :fresh)
        (*el-source-strings* (and (eq mode :native) (not (equal file "<repl>"))
                                 (cons (make-hash-table :test 'eq) (make-hash-table :test 'eql))))
        (*el-source-file* file) (*el-source-revision* revision)
        (*el-source-base* start) (*el-source-line* line) (*el-source-column* column)
        (*el-source-ranges* (make-hash-table :test 'eq))
        (*el-source-lines* (el-source-line-starts source))
        (*el-current-range* nil) (*el-lowering-path* nil)
        (*el-local-specials* nil) (*el-eval-bindings* nil)
        (position 0) (value nil))
    (progv (list (el-intern "lexical-binding"))
        (list (el-binding-value (el-intern "lexical-binding") lexical))
      (loop
        (multiple-value-bind (form end eof)
            (el-read-input source position (length source) nil
                           (when *el-source-strings* (clrhash (car *el-source-strings*))))
          (when eof (return value))
          (setq position end)
          (when (or (not include) (funcall include form))
            (setq value (el-run-form form nil debug))))))))
