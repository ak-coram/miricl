;;;; Elisp symbols, dispatch, conditions and primitives in plain miricl.
(in-package #:miriel)

;; Reserve CL symbol cells for HIR dynamic bindings. A separate global cell
;; lets defvar initialize a void top-level binding even inside a dynamic let.
;; Guest aliases and plists never affect CL definitions, even on nil and t.
(defvar *el-globals* (make-hash-table :test 'eq))
(defvar *el-void* (gensym))
(defvar *el-functions* (make-hash-table :test 'eq))
(defvar *el-parameters* (make-hash-table :test 'eq))
(defvar *el-documents* (make-hash-table :test 'eq))
(defvar *el-documentation-reader* nil)
(defvar *el-specials* (make-hash-table :test 'eq))
(defvar *el-constants* nil)
(defvar *el-plists* (make-hash-table :test 'eq))
(defvar *el-struct-types* (make-hash-table :test 'eq))
(defvar *el-aliases* (make-hash-table :test 'eq))
;; T marks ordinary automatic locals. The editor registers per-buffer
;; fields with a keyword describing their local write checks.
(defvar *el-automatic-locals* (make-hash-table :test 'eq))
(defvar *el-watchers* nil)
(defvar *el-notifying* nil)
;; NIL in a standalone language session. The editor installs the table
;; belonging to the current buffer on every switch.
(defvar *el-locals* nil)
;; In editor sessions the buffer and its local table change together.
(defvar *el-buffer* nil)
;; Names owned by the selected terminal in an editor session.
(defvar *el-terminal-locals* nil)
(defvar *el-loading* nil)
(defvar *el-undo-load* nil)
(defvar *el-lambda-metadata* nil)
(defvar *el-native-parameters* nil)
(defvar *el-primitives* (make-hash-table :test 'eq))

(defun el-note-load (item)
  (when *el-loading*
    (let ((symbol (el-intern-literal "current-load-list")))
      (el-set symbol (cons item (el-value symbol))))))

(defun el-wrong-type (predicate x)
  (el-signal "wrong-type-argument" (list (el-intern predicate) x)))

;; Consult the live guest binding only for positioned occurrences. In
;; particular, EL-CELL must never need that binding to look itself up.
(defun el-positions-enabled-p ()
  (let ((value (el-cell (el-intern-literal "symbols-with-pos-enabled"))))
    (and value (not (eq value *el-void*)))))

(defun el-enabled-position-p (object)
  (and (el-symbol-with-pos-p object) (el-positions-enabled-p)))

(defun el-symbol-p (object)
  (or (symbolp object) (el-enabled-position-p object)))

(defun el-remove-pos (object)
  (if (or (symbolp object) (not (el-symbol-with-pos-p object))) object
      (el-symbol-with-pos-symbol object)))

(defmacro el-check-symbol-package (form)
  (let ((sym (gensym)))
    `(let ((,sym ,form))
       (unless (or (null ,sym) (eq ,sym t)
                   (let ((home (symbol-package ,sym)))
                     (or (null home) (eq home *el-standard-obarray*))))
         (el-wrong-type "symbolp" ,sym))
       ,sym)))

(defun el-check-symbol (sym)
  (cond ((symbolp sym) (el-check-symbol-package sym))
        ((el-enabled-position-p sym) (el-check-symbol (el-symbol-with-pos-symbol sym)))
        (t (el-wrong-type "symbolp" sym))))

(defun el-bare-symbol (object)
  (let ((sym (el-remove-pos object)))
    (unless (symbolp sym)
      (el-signal "wrong-type-argument"
                 (list (list (el-intern "symbolp") (el-intern "symbol-with-pos-p")) object)))
    (el-check-symbol sym)))

(defun el-constant-symbol-p (sym)
  ;; GNU lread.c marks nil, t and initial-obarray keywords both
  ;; self-valued and special. Uninterning leaves these attributes intact.
  (or (null sym) (eq sym t) (el-keyword-p sym)
      (and (null (symbol-package sym)) (get sym 'el-former-keyword))))

(defun el-writable-symbol (sym &optional value)
  (setq sym (el-check-symbol sym))
  ;; Setting a keyword to itself succeeds without changing its cell.
  (when (or (el-constant-symbol-p sym) (member sym *el-constants*))
    (when (and (el-keyword-p sym) (el-eq value sym))
      (return-from el-writable-symbol nil))
    (el-signal "setting-constant" (list sym)))
  sym)

(defun el-variable-target (sym &optional forbidden)
  (setq sym (el-check-symbol sym))
  (loop
    (when (and forbidden (eq forbidden sym))
      (el-signal "cyclic-variable-indirection" (list sym)))
    (let ((next (gethash sym *el-aliases*)))
      (if next (setq sym next) (return sym)))))

;; A local follows its buffer through nested switches. When the local
;; is removed, TABLE becomes (original table . saved value). This keeps
;; top-level writes live without shadowing a newly created local.
(defstruct el-local-binding table value outer)
;; A default is visible in every buffer without a local. Only its origin
;; suppresses automatic localization by an ordinary SET.
(defstruct (el-buffer-default-binding
             (:include el-local-binding)
             (:constructor make-el-buffer-default-binding (table value outer origin)))
  origin)

;; The first slot of a compiled call starts at T. A single dynamic binding
;; only needs its name, or (name . holder) when it hides another binding.
;; Writable names exclude NIL and T. Inspected calls use a full record.
(defstruct el-live-frame evaluated caller bindings displaced saves)
(defvar *el-frames* nil)
(defvar *el-active-frame* nil)

;; The host owns the WasmGC heap. Let an embedding observe successful
;; bulk allocations without retaining the allocated sequence.
(defvar *el-allocation-observer* nil)
(defmacro el-sampled-sequence (name form)
  (let ((result (gensym)) (observer (gensym)))
    `(let ((,result ,form) (,observer *el-allocation-observer*))
       (when ,observer (funcall ,observer ,name ,result))
       ,result)))

(defun el-frame-caller (stack)
  ;; A primitive such as FUNCALL can invoke another function before
  ;; returning to its caller. It introduces no lexical scope itself.
  (let ((state (caar stack)) (parent (caadr stack)))
    (cond ((el-live-frame-p state) (el-live-frame-caller state))
          ((and (el-live-frame-p parent) (el-live-frame-evaluated parent))
           (el-live-frame-caller parent)))))

(defun el-frame-state (stack)
  (let ((state (caar stack)))
    (cond ((null stack) nil)
          ((el-live-frame-p state) state)
          (t (setf (caar stack)
                   (make-el-live-frame
                    :evaluated t :caller (el-frame-caller stack)
                    :displaced (cond ((eq state t) nil)
                                     ((consp state) (list state))
                                     (t (acons state *el-void* nil)))))))))

(defun el-outer-binding (sym)
  (if (boundp sym)
      (let ((value (symbol-value sym)))
        (if (el-local-binding-p value) value
            (set sym (make-el-local-binding :value value :outer *el-void*))))
      *el-void*))

(defun el-local-p (sym)
  (and *el-locals* (nth-value 1 (gethash sym *el-locals*))))

(defun el-buffer-field-p (sym)
  (keywordp (gethash sym *el-automatic-locals*)))

(defun el-built-in-variable-p (sym)
  (or (get sym 'el-forwarded) (el-buffer-field-p sym)))

;; Unlike per-buffer fields, a forwarded global also checks its default
;; and every dynamic binding. Localizing the symbol preserves that rule.
(defun el-forwarded-value (sym value)
  (case (get sym 'el-forwarded)
    (:boolean (not (null value)))
    (:integer
     (unless (integerp value) (el-wrong-type "integerp" value))
     ;; GNU's DEFVAR_INT stores an intmax_t, including boxed integers.
     (unless (typep value '(signed-byte 64)) (el-signal "overflow-error" (list value)))
     value)
    (otherwise value)))

(defun el-wrong-choice (choices value)
  (el-signal "error"
             (list (with-output-to-string (out)
                     (write-string "One of " out)
                     (loop for (choice . rest) on choices do
                       (write-string (el-symbol-name (el-remove-pos choice)) out)
                       (write-string (cond ((null rest) " should be specified")
                                           ((null (cdr rest)) " or ")
                                           (t ", ")) out)))
                   value)))

(defun el-check-buffer-choice (sym value)
  (let ((choices (el-get sym (el-intern "choice"))))
    ;; Lisp can replace the list or mutate its tail between assignments.
    (unless (consp choices) (el-wrong-type "consp" choices))
    (el-list-length choices)
    (mapc #'el-check-symbol choices)
    (unless (member value choices :test #'el-eq)
      (el-wrong-choice choices value))))

(defun el-check-buffer-fraction (value)
  (unless (realp value) (el-wrong-type "numberp" value))
  (let ((range (el-get (el-intern "fraction") (el-intern "range"))))
    (unless (and (consp range) (realp (car range)) (realp (cdr range)))
      (el-signal "error" (list "Invalid fraction range" range)))
    (let ((low (car range)) (high (cdr range)))
      (unless (and (not (el-nan-p low)) (not (el-nan-p value)) (not (el-nan-p high))
                   (<= low value high))
        (el-signal "error" (list (format nil "Value should be from ~A to ~A"
                                         (print-elisp low) (print-elisp high))
                                 value))))))

(defun el-checked-buffer-value (sym value &optional (kind (gethash sym *el-automatic-locals*)))
  ;; Every per-buffer field accepts nil. Only the choice and range
  ;; parameters are Lisp properties. The predicate itself is fixed.
  (when value
    (case kind
      (:integer (unless (integerp value) (el-wrong-type "integerp" value)))
      (:string (unless (el-string-p value) (el-wrong-type "stringp" value)))
      (:symbol (unless (el-symbol-p value) (el-wrong-type "symbolp" value)))
      (:choice (el-check-buffer-choice sym value))
      (:fraction (el-check-buffer-fraction value))))
  value)

(defun el-binding-cell (sym value hold pending)
  ;; A watched LET reserves the old value first. Only the proposed
  ;; value is subject to checks, after the entry callback returns.
  (unless pending (setq value (el-forwarded-value sym value)))
  (cond ((el-local-p sym)
         (make-el-local-binding :table *el-locals*
                                :value (if pending value (el-checked-buffer-value sym value))
                                :outer (el-outer-binding sym)))
        ;; A manually localized symbol may become automatic inside LET.
        ((and *el-locals* (or (gethash sym *el-automatic-locals*) (get sym 'el-explicit-local)))
         (make-el-buffer-default-binding nil value (el-outer-binding sym) *el-locals*))
        (hold (make-el-local-binding :value value :outer (el-outer-binding sym)))
        (t value)))

(defun el-binding-value (sym value &optional hold pending)
  ;; A compiled caller can be inspected without an enclosing EVAL.
  ;; Only the first binding of a name matters at the call boundary.
  (let* ((frame (car *el-frames*)) (state (car frame)))
    (cond ((eq state t)
           (let ((outer (el-outer-binding sym)))
             (setf (car frame) (if (eq outer *el-void*) sym (cons sym outer)))))
          ((and frame (not (eq state sym)))
           (let ((live (el-frame-state *el-frames*)))
             (unless (assoc sym (el-live-frame-displaced live))
               (push (cons sym (el-outer-binding sym)) (el-live-frame-displaced live)))))))
  (el-binding-cell sym value hold pending))

(defun el-dynamic-cell (sym table)
  (loop for cell = (symbol-value sym) then (el-local-binding-outer cell)
        while (el-local-binding-p cell)
        when (eq table (el-local-binding-table cell)) return cell
        finally (return cell)))

(defun el-default-bound-here-p (cell)
  ;; A LET made here still counts beneath a newer default LET in
  ;; another buffer. In that case SET writes the innermost default.
  (loop for binding = cell then (el-local-binding-outer binding)
        while (el-local-binding-p binding)
        thereis (and (el-buffer-default-binding-p binding)
                     (eq *el-locals* (el-buffer-default-binding-origin binding)))))

(defun el-cell (sym)
  ;; A bare, unaliased reference still needs its package checked.
  (setq sym (if (and (symbolp sym) (not (gethash sym *el-aliases*)))
                (el-check-symbol-package sym)
                (el-variable-target sym)))
  (when (el-constant-symbol-p sym) (return-from el-cell sym))
  (when *el-locals*
    ;; Both NIL and the void marker can shadow a default binding.
    (multiple-value-bind (local present) (gethash sym *el-locals*)
      (when present
        (unless (boundp sym) (return-from el-cell local))
        ;; Walking the dynamic bindings can poll. Reread the local on a miss.
        (let ((cell (el-dynamic-cell sym *el-locals*)))
          (return-from el-cell
            (if (el-local-binding-p cell) (el-local-binding-value cell)
                (values (gethash sym *el-locals*))))))))
  (cond ((boundp sym)
         (let ((cell (el-dynamic-cell sym nil)))
           (cond ((el-local-binding-p cell) (el-local-binding-value cell))
                 ((and (eq cell *el-void*) (el-local-binding-p (symbol-value sym)))
                  (values (gethash sym *el-globals* *el-void*)))
                 (t cell))))
        (t (values (gethash sym *el-globals* *el-void*)))))

(defun el-value (sym)
  (let ((x (el-cell sym)))
    (if (eq x *el-void*) (el-signal "void-variable" (list sym)) x)))

(defun el-active-watchers (sym)
  (and *el-watchers* (not (member sym *el-notifying*)) (gethash sym *el-watchers*)))

(defun el-notify-variable (sym value operation &optional where)
  ;; A watcher sees the old value and may modify the watcher list or
  ;; set the variable itself. On UNLET its buffer need not be current.
  (let ((watchers (el-active-watchers sym)))
    (when watchers
      (el-list-length watchers)
      (let ((*el-notifying* (cons sym *el-notifying*)))
        (dolist (fn (copy-list watchers))
          (el-funcall fn sym value (el-intern operation) where))))))

(defun el-store-variable (sym input)
  ;; SET and SET-DEFAULT return the original input even if a boolean
  ;; cell stores T. Watchers have already seen the proposed value.
  (let* ((local (el-local-p sym))
         (cell (and (boundp sym) (el-dynamic-cell sym (and local *el-locals*))))
         (kind (and *el-locals* (gethash sym *el-automatic-locals*)))
         (check-field (and kind input (keywordp kind) (not (eq kind :any))))
         (temporary (and (not local)
                         (if kind (and cell (el-default-bound-here-p cell))
                             (or (el-local-binding-p cell)
                                 (and (boundp sym) (not (el-local-binding-p (symbol-value sym)))))))))
    ;; Even a rejected first SET establishes an automatic local with the
    ;; old value, unless the write goes to an intervening default LET.
    (when (and kind (not local) (not temporary)
               (or check-field (eq (get sym 'el-forwarded) :integer)))
      (setf (gethash sym *el-locals*) (el-cell sym)))
    (let ((value (el-forwarded-value sym input)))
      (cond (temporary
             ;; SET under a default LET changes the temporary default before
             ;; checking a per-buffer field. SET-DEFAULT has no local table.
             (if (el-local-binding-p cell) (setf (el-local-binding-value cell) value)
                 (set sym value))
             (when check-field (el-checked-buffer-value sym value kind)))
            ((or local kind)
             (when check-field (el-checked-buffer-value sym value kind))
             (if (and local (el-local-binding-p cell)) (setf (el-local-binding-value cell) value)
                 (setf (gethash sym *el-locals*) value)))
            (t (setf (gethash sym *el-globals*) value))))
    input))

(defun el-quit-control-p (sym)
  (or (eq sym (el-intern-literal "quit-flag"))
      (eq sym (el-intern-literal "inhibit-quit"))))

(defun el-check-quit (&optional saved)
  ;; A Lisp request, like C-g, uses the current dynamic bindings. Consume
  ;; it before signalling so a handler can continue or request another.
  (let* ((flag (el-intern-literal "quit-flag"))
         (value (el-cell flag)))
    ;; GNU unbind_to preserves a pending request across restoration of
    ;; quit-flag itself unless the outer binding has its own request.
    (when (and saved (not (eq saved *el-void*)) (null value))
      (setq value (el-store-variable flag saved)))
    (when (and value (not (eq value *el-void*))
               (not (el-cell (el-intern-literal "inhibit-quit"))))
      (el-store-variable flag nil)
      (cond ((and (eq value (el-intern-literal "kill-emacs")) (el-fboundp value))
             (el-funcall value))
            ((el-eq value (el-cell (el-intern-literal "throw-on-input")))
             (el-throw value t))
            (t (el-signal "quit"))))))

(defmacro el-with-inhibited-quit (&body body)
  (let ((inhibit (gensym)))
    `(let ((,inhibit (el-intern-literal "inhibit-quit")))
       (unwind-protect
            (progv (list ,inhibit) (list (el-binding-value ,inhibit t)) ,@body)
         (el-check-quit)))))

(defun el-set (name value &optional (notify t))
  (setq name (el-writable-symbol name value))
  (unless name (return-from el-set value))
  (let ((sym (el-variable-target name)))
    (when (and notify (el-active-watchers sym))
      (if (eq value *el-void*) (el-notify-variable sym nil "makunbound")
          (el-notify-variable sym value "set"
                              (and *el-locals*
                                   (or (el-local-p sym) (gethash sym *el-automatic-locals*))
                                   *el-buffer*)))
      ;; The watcher may detach NAME or redirect any link in its chain.
      (setq sym (el-variable-target name))
      ;; SET on an inherited per-buffer field also writes the default
      ;; when this buffer owns a default LET. The second callback can
      ;; change the requested alias or switch the current buffer.
      (when (and *el-locals* (el-buffer-field-p sym) (not (el-local-p sym))
                 (boundp sym) (el-default-bound-here-p (el-dynamic-cell sym nil)))
        (let ((table *el-locals*))
          (el-notify-variable sym value "set")
          (let ((*el-locals* table))
            (return-from el-set (el-store-variable (el-variable-target name) value))))))
    (prog1 (el-store-variable sym value)
      ;; The editor handles its own physical interrupt after setting
      ;; the flag internally without notifying Lisp.
      (when (and notify (el-quit-control-p sym)) (el-check-quit)))))

(defun el-localized-variable-p (sym)
  (or (gethash sym *el-automatic-locals*) (get sym 'el-explicit-local)
      (member sym *el-terminal-locals*)))

(defun el-set-default (name value)
  (setq name (el-writable-symbol name value))
  (unless name (return-from el-set-default value))
  (let ((sym (el-variable-target name)))
    (when (and *el-watchers* (gethash sym *el-watchers*))
      ;; GNU notifies for an alias, forwarded or localized variable before
      ;; resolving the live target. Non-localized globals then use SET,
      ;; including any watcher installed by the first callback.
      (when (or (not (eq name sym)) (get sym 'el-forwarded) (el-localized-variable-p sym))
        (el-notify-variable sym value "set")
        (setq sym (el-variable-target name)))
      (unless (el-localized-variable-p sym)
        (return-from el-set-default (el-set name value))))
    ;; Watchers still see the current buffer. Only the default store
    ;; ignores its local bindings.
    (prog1 (let ((*el-locals* nil)) (el-store-variable sym value))
      (when (el-quit-control-p sym) (el-check-quit)))))

(defun el-toplevel-boundp (sym)
  (setq sym (el-variable-target sym))
  (or (el-constant-symbol-p sym) (nth-value 1 (gethash sym *el-globals*))))

(defun el-default-boundp (sym)
  (not (eq (el-cell sym) *el-void*)))

(defun el-mark-special (sym)
  (setf (gethash (el-writable-symbol sym) *el-specials*) t)
  sym)

(defun el-special-p (sym)
  (multiple-value-bind (special declared) (gethash sym *el-specials*)
    (if declared special (el-constant-symbol-p sym))))

(defun el-localizable-variable (sym)
  (let ((target (el-variable-target (el-writable-symbol sym))))
    (when (member target *el-terminal-locals*)
      (el-error "Symbol ~A may not be buffer-local" (el-symbol-name target)))
    target))

(defun el-make-variable-buffer-local (sym)
  ;; A per-buffer field already has this property, even if read-only.
  (unless (el-buffer-field-p (el-variable-target sym))
    (let ((target (el-localizable-variable sym)))
      (unless (el-toplevel-boundp target) (setf (gethash target *el-globals*) nil))
      (setf (gethash target *el-automatic-locals*) t)))
  sym)

(defun el-defvar (sym value &optional doc)
  (el-mark-special sym)
  (el-note-load sym)
  (unless (el-toplevel-boundp sym) (setf (gethash (el-variable-target sym) *el-globals*) value))
  (when doc (el-put sym (el-intern "variable-documentation") doc))
  sym)

(defun el-defconst (sym value &optional doc)
  (el-mark-special sym)
  (el-note-load sym)
  (when doc (el-put sym (el-intern "variable-documentation") doc))
  (el-set-default sym value)
  (el-put sym (el-intern "risky-local-variable") t)
  sym)

(defun el-symbol-function (sym)
  (values (gethash (el-check-symbol sym) *el-functions*)))

(defun el-arglist (sym)
  (gethash sym *el-parameters*))

(defun el-document-text (value raw)
  (let ((text (cond ((el-string-p value) value)
                    ((and (integerp value) *el-documentation-reader*)
                     (funcall *el-documentation-reader* (abs value)))))
        (substitute (el-intern "substitute-command-keys")))
    (if (and text (not raw) (el-symbol-function substitute))
        (el-funcall substitute text)
        text)))

(defun el-indirect (x &optional forbidden)
  ;; Alias cycles are rejected before committing a new function cell.
  ;; Return the owner too, for callers that need definition metadata.
  (let (owner positioned)
    (loop while (and x (not (functionp x)))
          do (unless (symbolp x)
               (unless (el-enabled-position-p x) (return))
               ;; An alias stored with positions disabled can become
               ;; cyclic when its target starts acting as a symbol.
               (when (member x positioned) (el-signal "cyclic-function-indirection" (list x)))
               (push x positioned)
               (setq x (el-symbol-with-pos-symbol x))
               (unless x (return)))
             (when (eq x forbidden) (el-signal "cyclic-function-indirection" (list x)))
             (setq owner x x (el-symbol-function x)))
    (values x owner)))

(defun el-native-entry-p (entry)
  (and (functionp entry)
       (miricl-compiler::compiler-primitive 26 entry)
       (not (miricl-compiler::compiler-primitive 44 entry))))

(defun el-native-function-info (fn)
  ;; Look up the callable itself, never a symbol or a macro's expander.
  ;; A factory can exist before its body has been installed. Inspect
  ;; both entries without forcing a pending definition.
  (when (functionp fn)
    (let ((info (and *el-lambda-metadata* (gethash fn *el-lambda-metadata*))))
      (cond (info
             ;; A positioned-argument guard can itself be native even
             ;; when the function it guards was built for HIR.
             (and (eq (getf info :mode) :native)
                  (el-native-entry-p fn) (el-native-entry-p (getf info :entry)) info))
            ;; Direct native callbacks have no wrapper or inspectable
            ;; source. Edebug traverses even these in frame arguments.
            (*el-native-parameters*
             (multiple-value-bind (args present) (gethash fn *el-native-parameters*)
               (when (and present (el-native-entry-p fn))
                 (list :native-arity (el-argument-arity fn args) :parameters args))))))))

(defun el-native-subr-info (fn)
  ;; Native execution and the public representation are independent.
  ;; A source closure still exposes its body and captured cells.
  (let ((info (el-native-function-info fn)))
    (and (getf info :native-arity) (not (getf info :source-body)) info)))

(defun el-public-parameters (parameters)
  (mapcar (lambda (arg)
            (case arg
              (&optional (el-intern "&optional"))
              (&rest (el-intern "&rest"))
              (otherwise arg)))
          parameters))

(defun el-native-subr-doc (info)
  ;; Help reads the names of compiled arguments from the usage suffix.
  ;; Build it from the signature on demand instead of storing a second
  ;; copy of every lambda list in the image.
  (let ((doc (getf info :doc))
        (args (if (getf info :lexical) (getf info :args)
                  (el-public-parameters (getf info :parameters)))))
    ;; Help itself is loaded after the first native definitions.
    (if (and args (el-fboundp (el-intern "help-add-fundoc-usage")))
        (let ((*el-match-data* nil) (*el-match-buffer* nil))
          (declare (special *el-match-data* *el-match-buffer*))
          (el-funcall (el-intern "help-add-fundoc-usage") doc args))
        doc)))

(defun el-documentation (function &optional raw)
  (let ((property (el-intern "function-documentation")))
    (if (and (el-symbol-p function) (el-get function property))
        (el-funcall (el-intern "documentation-property") function property raw)
        (multiple-value-bind (fn owner) (el-indirect function)
          (unless fn (el-signal "void-function" (list function)))
          (el-document-text
           (or (gethash function *el-documents*) (gethash fn *el-documents*)
               (and owner (gethash owner *el-documents*))
               (let* ((body (if (el-guest-form-p fn "macro") (cdr fn) fn))
                      (info (el-native-subr-info body))
                      (doc (if info (el-native-subr-doc info) (getf (el-lambda-info fn) :doc))))
                 (when (el-string-p doc) doc))
               (when (el-symbol-function property) (el-funcall property fn)))
           raw)))))

(defun el-save-function-cell (sym)
  (when *el-undo-load*
    ;; An absent cell enables a bootstrap macro. An explicit nil from
    ;; fmakunbound masks it. A failed require must restore either state.
    (push (list sym (gethash sym *el-functions* *el-void*) (gethash sym *el-documents*)
                (multiple-value-list (el-arglist sym)))
          (car *el-undo-load*))))

(defun el-record-function-history (sym old)
  ;; The final item identifies the defining file, including for eval-buffer
  ;; inside a load. An interactive definition has no file.
  (let* ((items (el-cell (el-intern-literal "current-load-list")))
         (size (el-list-length items t))
         (tail (and (plusp size) (nthcdr (1- size) items)))
         (file (and (null (cdr tail)) (el-string-p (car tail)) (car tail)))
         (key (el-intern-literal "function-history"))
         (history (el-get sym key)))
    ;; loadhist.el expects (FILE PREVIOUS-DEFINITION ...). On a reload
    ;; keep the definition that preceded this file's first change. If a
    ;; different file has since intervened, splice out the inactive entry.
    (multiple-value-bind (entry previous) (el-scan-plist history file #'el-equal :member)
      (unless (and entry (eq entry history))
        (when entry
          ;; The match can precede a malformed tail. Validate the whole
          ;; history before modifying the shared list.
          (el-list-length history)
          (setf (cdr previous) (cdr entry)))
        (el-put sym key (list* file old history))))))

(defun el-store-function (sym fn &optional definition doc (args nil supplied))
  (setq sym (el-check-symbol sym))
  (when (null sym) (el-signal "setting-constant" (list sym)))
  (when definition
    (when *el-loading* (el-note-load (cons (el-intern-literal "defun") sym)))
    (let ((old (el-symbol-function sym)))
      (when old (el-record-function-history sym old)))
    ;; nadvice.el can attach advice before an autoload is resolved. The
    ;; setter owns the actual FSET, including its alias cycle check.
    (let ((setter (el-get sym (el-intern-literal "defalias-fset-function"))))
      (when setter
        (el-save-function-cell sym)
        (el-funcall setter sym fn)
        (when doc (el-put sym (el-intern-literal "function-documentation") doc))
        (return-from el-store-function fn))))
  (miricl-threads:without-interrupts
    ;; A current-load-list watcher may have changed the alias chain.
    (el-indirect fn sym)
    ;; Upstream defun in byte-run.el expands to defalias of a lambda.
    ;; Preserve its first installed name for backtraces through aliases.
    ;; Primitive registration starts before lower.lisp defines this lookup.
    (when (fboundp 'el-lambda-info)
      (let ((info (el-lambda-info fn)))
        (when (and info (null (getf info :name))) (setf (getf info :name) sym))))
    (when definition (el-save-function-cell sym))
    (if supplied (setf (gethash sym *el-parameters*) args) (remhash sym *el-parameters*))
    (if doc (setf (gethash sym *el-documents*) doc) (remhash sym *el-documents*))
    (if (eq fn *el-void*) (remhash sym *el-functions*)
        (setf (gethash sym *el-functions*) fn))))

(defun el-fset (sym fn &optional doc (args nil supplied))
  ;; A source definition participates in load history and rollback.
  ;; Plain Lisp fset stores a cell without defining a library binding.
  ;; In particular, eval-after-load keeps its uninterned hook callable
  ;; even if a surrounding require fails.
  (if supplied (el-store-function sym fn t doc args)
      (el-store-function sym fn t doc)))

(defun el-defmacro (sym fn &optional doc args)
  (el-fset sym (cons (el-intern "macro") fn) doc args)
  sym)

(defun el-macro-autoload-p (fn)
  ;; GNU's generated ldefs-boot.el still uses the historical T spelling.
  (and (consp fn) (el-eq (car fn) (el-intern "autoload"))
       (progn (el-list-length fn)
              (or (el-eq (fifth fn) t) (el-eq (fifth fn) (el-intern "macro"))))))

;; Give unevaluated primitives their own function cells. Lisp code can
;; compare, save, alias and restore them just like ordinary subrs.
(defstruct el-special-form operator minimum expander)
(setf (gethash 'el-special-form *el-struct-types*) (el-intern "subr"))

(defun el-register-special (operator minimum &optional expander)
  (let ((name (el-intern (string-downcase (symbol-name operator))))
        (object (make-el-special-form :operator operator :minimum minimum :expander expander)))
    (el-store-function name object)
    (setf (gethash object *el-primitives*) (list name))))

(defun el-macro (sym)
  (let ((fn (el-indirect sym)))
    (when (el-macro-autoload-p fn)
      (el-load-autoload (el-check-symbol sym) fn)
      (setf fn (el-indirect sym)))
    (when (and (consp fn) (el-eq (car fn) (el-intern "macro")))
      (el-function (cdr fn)))))

(defvar *el-operators*)

(defun el-bootstrap-operator (name)
  ;; Frontend macros supply their own expansion until the library
  ;; installs them. An explicit fmakunbound still makes a name void.
  (when (and name (boundp '*el-operators*) (not (nth-value 1 (gethash name *el-functions*))))
    (gethash name *el-operators*)))

(defun el-fboundp (symbol)
  (not (null (or (el-symbol-function symbol) (el-bootstrap-operator (el-remove-pos symbol))))))

(defun el-operator (object)
  (multiple-value-bind (fn name) (el-indirect object)
    (values (cond ((el-special-form-p fn) (el-special-form-operator fn))
                  ((null fn) (el-bootstrap-operator name)))
            fn)))

(defun el-resolve-indirect (designator value)
  ;; A bare symbol's first cell has already been read. Positioned
  ;; occurrences still depend on the current guest binding.
  (let ((fn (cond ((symbolp designator) (el-indirect value))
                  ((el-enabled-position-p designator)
                   (el-indirect (el-symbol-function (el-symbol-with-pos-symbol designator))))
                  (t designator))))
    (cond ((functionp fn) fn)
          ((el-special-form-p fn) (el-signal "invalid-function" (list fn)))
          ((and (not fn) (el-operator designator)) (el-signal "invalid-function" (list designator)))
          ((null fn) (el-signal "void-function" (list designator)))
          ((and (consp fn) (el-eq (car fn) (el-intern-literal "lambda"))) (eval-form fn nil))
          ((and (consp fn) (el-eq (car fn) (el-intern-literal "autoload")) (el-symbol-p designator))
           (el-load-autoload (el-check-symbol designator) fn)
           (el-function designator))
          (t (el-signal "invalid-function" (list designator))))))

;; Share the live lookup across the three resolvers. Only a callable
;; can bypass indirection, autoload and the operator checks above.
(defmacro el-resolve-function (form)
  (let ((name (gensym)) (value (gensym)))
    `(let* ((,name ,form)
            (,value (if (and ,name (symbolp ,name))
                        (gethash (el-check-symbol-package ,name) *el-functions*)
                        ,name)))
       (if (functionp ,value) ,value (el-resolve-indirect ,name ,value)))))

(defun el-function (designator)
  (el-resolve-function designator))

(defun el-function-p (x)
  (let ((fn (el-indirect x)))
    (or (functionp fn)
        (and (consp fn)
             (or (el-eq (car fn) (el-intern-literal "lambda"))
                 (and (el-eq (car fn) (el-intern-literal "autoload")) (not (nth 4 fn))))))))

(defun el-funcall (fn &rest args)
  (values (apply (el-function fn) args)))

(defun el-list-length (x &optional tolerant)
  ;; Return the length of a proper list. In tolerant mode, stop at a dotted
  ;; tail or return an upper bound on the number of cells in a cycle.
  (let ((n 0) (slow x) (fast x))
    (loop while (consp fast)
          do (incf n) (setf fast (cdr fast))
             (when (evenp n)
               (setf slow (cdr slow))
               (when (eq fast slow)
                 (if tolerant (return-from el-list-length (* 2 n))
                     (el-signal "circular-list" (list x))))))
    (when (and fast (not tolerant)) (el-wrong-type "listp" fast))
    n))

;; Sequence constructors can consume the final list directly, even when
;; it would not fit in the VM's argument vector. Key these entries by the
;; actual primitive so aliases and redefinitions follow normal dispatch.
(defvar *el-list-entries* (make-hash-table :test 'eq))

(defun el-spread-arguments (fn args)
  (unless args
    ;; A single list supplies both the function and its arguments.
    (unless (listp fn) (el-wrong-type "listp" fn))
    (setq args (list (cdr fn)) fn (car fn)))
  (let ((tail (car (last args))))
    (el-list-length tail)
    (values fn (if (cdr args) (append (butlast args) tail) tail))))

(defun el-apply (fn &rest args)
  (multiple-value-bind (name values) (el-spread-arguments fn args)
    (let* ((function (el-function name)) (entry (gethash function *el-list-entries*)))
      (values (if entry (funcall entry values) (apply function values))))))

(defun el-object-eq (left right)
  ;; Elisp guarantees identity for equal fixnums, including results of
  ;; bignum arithmetic that are still boxed. Check INTEGERP first to
  ;; keep nonintegers off the general TYPEP path.
  (or (eq left right) (and (integerp left) (typep left 'fixnum) (eql left right))))

(defun el-position-eq (a b)
  ;; A mismatching pair of bare symbols is common in property lists.
  (and (if (symbolp a)
           (and (not (symbolp b)) (el-symbol-with-pos-p b) (eq a (el-symbol-with-pos-symbol b)))
           (and (el-symbol-with-pos-p a) (eq (el-symbol-with-pos-symbol a) (el-remove-pos b))))
       (el-positions-enabled-p)))

(defun el-eq (left right)
  (or (el-object-eq left right) (el-position-eq left right)))

(defun el-eql (left right)
  (or (eql left right) (el-position-eq left right)))

(defun el-scan-plist (plist key predicate action)
  ;; Return the preceding pair too, for insertion or removal.
  ;; A match before a malformed tail still counts. Only plist-member may
  ;; match a final key without a value. plist-get tolerates malformed lists.
  (let ((tail plist) (slow plist) (advance nil) previous)
    (loop while (consp tail)
          do (unless (or (eq action :member) (consp (cdr tail))) (return))
             (when (if predicate (el-funcall predicate (car tail) key) (el-eq (car tail) key))
               (return-from el-scan-plist (values tail previous)))
             (setf previous tail tail (cdr tail))
             (unless (consp tail) (return))
             (setf tail (cdr tail))
             (when advance
               (setf slow (cddr slow))
               (when (eq slow tail)
                 (if (eq action :get) (return-from el-scan-plist nil)
                     (el-signal "circular-list" (list plist)))))
             (setf advance (not advance)))
    (when (and tail (not (eq action :get))) (el-wrong-type "plistp" plist))
    (values nil previous)))

(defun el-plist-member (plist key &optional predicate)
  (values (el-scan-plist plist key predicate :member)))

(defun el-plist-get (plist key &optional predicate)
  (cadr (el-scan-plist plist key predicate :get)))

(el-defvar (el-intern "char-property-alias-alist") nil)
(el-defvar (el-intern "default-text-properties") nil)
(defun el-lookup-char-property (plist prop &optional (textp t))
  ;; A direct nil shadows both the category and aliases.  Like GNU
  ;; intervals.c, look up aliases only in the original property list.
  (let ((entry (el-plist-member plist prop)))
    (if entry (cadr entry)
        (or (let ((category (el-plist-get plist (el-intern-literal "category"))))
              (and category (symbolp category) (el-get category prop)))
            (let ((aliases (el-value (el-intern-literal "char-property-alias-alist"))))
              (when aliases
                (el-list-length aliases)
                (let ((keys (cdr (find-if (lambda (item) (and (consp item) (eq (car item) prop)))
                                          aliases))))
                  (el-list-length keys)
                  (loop for key in keys thereis (el-plist-get plist key)))))
            (and textp (el-plist-get (el-value (el-intern-literal "default-text-properties")) prop))))))

(defun el-string-properties-at (index object)
  (loop for (start . plist) in (el-string-runs object)
        when (<= start index) return plist))

(defun el-plist-put (plist key value &optional predicate)
  (multiple-value-bind (tail previous) (el-scan-plist plist key predicate :put)
    (cond (tail (setf (cadr tail) value) plist)
          (previous (setf (cddr previous) (list key value)) plist)
          (t (list key value)))))

;; File compilation supplies declarations without mutating symbol-plist.
;; As in GNU Fget, a nil declaration still falls through to the live plist.
(defvar *el-plist-overrides* nil)

(defun el-get (sym key)
  (setq sym (el-check-symbol sym))
  (or (and *el-plist-overrides* (el-plist-get (gethash sym *el-plist-overrides*) key))
      (el-plist-get (gethash sym *el-plists*) key)))

(defun el-put (sym key value)
  (setq sym (el-check-symbol sym))
  (setf (gethash sym *el-plists*) (el-plist-put (gethash sym *el-plists*) key value))
  value)

(defun el-condition-p (sym parent)
  (or (el-eq sym parent)
      (let ((conditions (el-get sym (el-intern-literal "error-conditions"))))
        (if conditions (progn (el-list-length conditions) (not (null (member parent conditions :test #'el-eq))))
            (and (el-eq parent (el-intern-literal "error")) (not (el-eq sym (el-intern-literal "quit"))))))))

(defun el-install-errors (entries &optional (default-parent "error"))
  ;; Declare parents first. Condition handlers and ERT both inspect
  ;; the complete list of ancestors on the error symbol.
  (let ((conditions (el-intern "error-conditions")))
    (dolist (entry entries)
      (destructuring-bind (name message &optional (parent default-parent)) entry
        (let ((sym (el-intern name)))
          (el-put sym (el-intern "error-message") message)
          (el-put sym conditions
                  (cons sym (when parent (copy-list (el-get (el-intern parent) conditions))))))))))

(el-install-errors
  '(("error" "error" nil) ("user-error" "")
    ("arith-error" "Arithmetic error")
    ("domain-error" "Arithmetic domain error" "arith-error")
    ("singularity-error" "Arithmetic singularity error" "domain-error")
    ("range-error" "Arithmetic range error" "arith-error")
    ("overflow-error" "Arithmetic overflow error" "range-error")
    ("underflow-error" "Arithmetic underflow error" "range-error")
    ("wrong-type-argument" "Wrong type argument")
    ("wrong-length-argument" "Wrong length argument")
    ("args-out-of-range" "Args out of range")
    ("wrong-number-of-arguments" "Wrong number of arguments")
    ("void-function" "Symbol's function definition is void")
    ("void-variable" "Symbol's value as variable is void")
    ("invalid-function" "Invalid function")
    ("cyclic-function-indirection" "Symbol's chain of function indirections contains a loop")
    ("cyclic-variable-indirection" "Symbol's chain of variable indirections contains a loop")
    ("setting-constant" "Attempt to set a constant symbol")
    ("no-catch" "No catch for tag")
    ("circular-list" "List contains a loop")
    ("type-mismatch" "Types do not match")
    ("file-error" "File error")
    ("file-missing" "File is missing" "file-error")
    ("file-notify-error" "File notification error" "file-error")
    ("remote-file-error" "Remote file error" "file-error")
    ("end-of-file" "End of file during parsing")
    ("invalid-read-syntax" "Invalid read syntax")
    ("quit" "Quit" nil)))

(defun el-primitive-error (condition)
  (if (typep condition 'arithmetic-error)
      (el-signal "arith-error" nil)
      (let ((expected (type-error-expected-type condition)))
        (el-wrong-type
         (case expected
           (integer "integerp") ((number real) "numberp")
           (cons "consp") (list "listp") (symbol "symbolp")
           (string "stringp") (vector "arrayp") (hash-table "hash-table-p")
           (otherwise (princ-to-string expected)))
         (type-error-datum condition)))))

(defmacro el-primitive-result (form)
  ;; Translate after unwinding and preserve only the single Elisp result.
  `(values
    (handler-case (values ,form)
      ((or arithmetic-error type-error) (c) (el-primitive-error c)))))

(defun el-primitive-entry (sym args fn)
  ;; Native bodies share argument checks and Elisp condition translation
  ;; whether installed as primitives or attached to a library definition.
  (let ((minimum (or (position-if (lambda (x) (member x '(&optional &rest))) args)
                     (length args)))
        (maximum (unless (member '&rest args) (- (length args) (if (member '&optional args) 1 0)))))
    (lambda (&rest values)
      (let ((n (length values)))
        (unless (and (>= n minimum) (or (null maximum) (<= n maximum)))
          (el-signal "wrong-number-of-arguments" (list sym n))))
      (el-primitive-result (apply fn values)))))

(defun el-install-primitive (sym args function &optional doc)
  (let ((signature (mapcar (lambda (x) (el-intern (string-downcase (symbol-name x)))) args)))
    (el-fset sym function doc signature)
    (setf (gethash function *el-primitives*) (cons sym signature))
    (when doc (setf (gethash function *el-documents*) doc))
    function))

(defun el-register (name args fn &optional doc)
  (let ((sym (el-intern name)))
    (el-install-primitive sym args (el-primitive-entry sym args fn) doc)))

;; Only a call site with the matching arity may bypass the &rest wrapper.
;; Key by the wrapper itself so even two registrations of the same symbol
;; can have different entries. The public function cell always holds the
;; wrapper, including for aliases, saved subrs and indirect calls.
(defvar *el-unary-entries* (make-hash-table :test 'eq))
(defvar *el-binary-entries* (make-hash-table :test 'eq))

;; Lowering can recognize a test, but its result always depends on live
;; function cells. Record the public wrapper and its exact arity entry
;; when the runtime installs them, before loading any guest code.
(defvar *el-symbol-tests* nil)
(defvar *el-predicate-operators* nil)
(defvar *el-unary-predicates* nil)

(defun el-register-symbol-test (symbol probe)
  (let ((fn (gethash symbol *el-functions*)))
    (push (list symbol fn (gethash fn *el-unary-entries*) probe) *el-symbol-tests*)))

(defun el-symbol-test-p (name)
  (let ((entry (assoc name *el-symbol-tests*)))
    (and entry (eq (symbol-package name) *el-standard-obarray*)
         (eq (gethash name *el-functions*) (second entry))
         (eq (gethash (second entry) *el-unary-entries*) (third entry))
         (fourth entry))))

(defun el-predicate-operator (role)
  (second (assoc role *el-predicate-operators*)))

(defun el-unary-function (symbol)
  (let ((fn (el-resolve-function symbol)))
    (values (gethash fn *el-unary-entries* fn))))

(defun el-binary-function (symbol)
  (let ((fn (el-resolve-function symbol)))
    (values (gethash fn *el-binary-entries* fn))))

;; The direct body must return one value and handle its own argument
;; errors. Register only the required arity so an optional predicate
;; still runs through the wrapper's CL condition translation.
(defun el-register-direct (name args fn &optional doc)
  (let ((wrapper (el-register name args fn doc))
        (arity (or (position '&optional args) (length args))))
    (setf (gethash wrapper (ecase arity (1 *el-unary-entries*) (2 *el-binary-entries*))) fn)
    wrapper))

;; Otherwise, check the domain before doing any work. A miss goes through
;; the already selected wrapper even if an operand has changed its binding.
(defmacro el-guarded-entries (registration &rest entries)
  (let ((wrapper (gensym)))
    `(let ((,wrapper ,registration))
       ,@(loop for (args guard form) in entries
               for table = (ecase (length args) (1 '*el-unary-entries*) (2 '*el-binary-entries*))
               for test = (if (eq guard :integers)
                              `(and ,@(loop for arg in args collect `(integerp ,arg)))
                              guard)
               collect `(setf (gethash ,wrapper ,table)
                              (lambda ,args (if ,test ,form (funcall ,wrapper ,@args)))))
       ,wrapper)))

(defun el-register-list (name parameter entry)
  (let ((fn (el-register name (list '&rest parameter)
                         (lambda (&rest args) (funcall entry args)))))
    (setf (gethash fn *el-list-entries*) entry)
    fn))

(defun el-subr-p (object)
  (or (not (null (gethash object *el-primitives*)))
      (not (null (el-native-subr-info object)))))

(defun el-closure-p (object)
  (and (functionp object) (not (el-subr-p object))))

(defmacro def-el (name args &body body)
  (let ((doc (and (cdr body) (stringp (first body)) (pop body))))
    `(el-register ,name ',args (lambda ,args ,@body) ,doc)))

(defmacro el-primitives (&rest specifications)
  (let ((register (if (eq (car specifications) :direct)
                      (progn (pop specifications) 'el-register-direct)
                      'el-register)))
    `(progn ,@(loop for (name args function doc) in specifications
                    collect `(,register ,name ',args #',function ,doc)))))

(defmacro def-el-direct (name args &body body)
  `(el-register-direct ,name ',args (lambda ,args ,@body)))

(def-el-direct "natnump" (object) (and (integerp object) (>= object 0)))
(el-defvar (el-intern "symbols-with-pos-enabled") nil)
(dolist (name '("inhibit-quit" "quit-flag" "throw-on-input"))
  (el-defvar (el-intern name) nil))
(def-el-direct "symbol-with-pos-p" (object) (el-symbol-with-pos-p object))
(def-el-direct "symbol-with-pos-pos" (object)
  (unless (el-symbol-with-pos-p object) (el-wrong-type "symbol-with-pos-p" object))
  (el-symbol-with-pos-pos object))
(def-el-direct "position-symbol" (sym pos)
  (let ((symbol (el-bare-symbol sym)))
    (when (el-symbol-with-pos-p pos) (setq pos (el-symbol-with-pos-pos pos)))
    (unless (and (typep pos 'fixnum) (>= pos 0)) (el-wrong-type "fixnum-or-symbol-with-pos-p" pos))
    (make-el-symbol-with-pos :symbol symbol :pos pos)))

(def-el "documentation-stringp" (object)
  (or (el-string-p object) (typep object 'fixnum)
      (and (consp object) (el-string-p (car object)) (typep (cdr object) 'fixnum))))

(def-el-direct "subrp" (object) (el-subr-p object))
(def-el "internal-subr-documentation" (function)
  (if (gethash function *el-primitives*) (or (gethash function *el-documents*) 0)
      (let ((info (el-native-subr-info function)))
        (if info (el-native-subr-doc info) t))))
(defun el-subr-name (object)
  (let ((entry (gethash object *el-primitives*))
        (info (el-native-subr-info object)))
    (cond (entry (el-symbol-name (car entry)))
          (info (let ((name (getf info :name)))
                  (if name (el-symbol-name name) "anonymous-lambda"))))))

(def-el "subr-name" (object)
  (copy-seq (or (el-subr-name object) (el-wrong-type "subrp" object))))

(def-el "subr-type" (object)
  ;; GNU comp-function-type-spec asks about any native function, including
  ;; ones that retain source here. The signature gives the argument shape.
  (let ((info (el-native-function-info object)))
    (cond (info
           ;; A source closure exposes its argument list to mutation.
           ;; Revalidate it before walking it. Direct callbacks already
           ;; carry private, normalized parameters.
           (let ((args (or (getf info :parameters)
                           (el-lambda-parameters (getf info :args) nil t))))
             (list (el-intern "function")
                   (loop for (arg next) on args
                         unless (and (eq arg '&optional) (or (null next) (eq next '&rest)))
                           collect (case arg
                                     (&optional (el-intern "&optional"))
                                     (&rest (el-intern "&rest"))
                                     (otherwise t)))
                   (el-reflected-result-type (getf info :result-description)))))
          ((gethash object *el-primitives*) nil)
          (t (el-wrong-type "subrp" object)))))

(defun el-argument-arity (function args)
  ;; Lambda expressions passed directly to func-arity need not have gone
  ;; through the frontend. Check their spine and support both the Elisp
  ;; argument markers and those in the native closure's signature.
  (let ((count 0) optional)
    (loop repeat (el-list-length args t) for arg = (pop args) do
      (when (and (not (symbolp arg)) (el-enabled-position-p arg))
        (setq arg (el-symbol-with-pos-symbol arg)))
      (cond ((not (symbolp arg)) (el-signal "invalid-function" (list function)))
            ((or (eq arg '&rest) (eq arg (el-intern "&rest")))
             (return-from el-argument-arity (cons (or optional count) (el-intern "many"))))
            ((or (eq arg '&optional) (eq arg (el-intern "&optional")))
             (unless optional (setq optional count)))
            (t (incf count))))
    (when args (el-signal "invalid-function" (list function)))
    (cons (or optional count) count)))

(defun el-special-arity (object)
  (cons (el-special-form-minimum object) (el-intern "unevalled")))

(def-el "subr-arity" (object)
  (let ((arity (getf (el-native-subr-info object) :native-arity)))
    (cond (arity (cons (car arity) (cdr arity)))
          ((el-special-form-p object) (el-special-arity object))
          (t (el-argument-arity object (cdr (or (gethash object *el-primitives*)
                                                (el-wrong-type "subrp" object))))))))

(defun el-function-arity (function)
  (loop
    (multiple-value-bind (fn name) (el-indirect function)
      ;; A macro cons can acquire a different expander without fset.
      (when (el-guest-form-p fn "macro") (setq fn (cdr fn) name nil))
      (let ((arity (getf (el-native-subr-info fn) :native-arity)))
        (when arity (return (cons (car arity) (cdr arity)))))
      (when (and name (functionp fn))
        (multiple-value-bind (parameters present) (el-arglist name)
          (when present
            (return (el-argument-arity name parameters)))))
      (cond ((el-special-form-p fn) (return (el-special-arity fn)))
            ((null fn)
             (let ((op (el-bootstrap-operator name)))
               (unless op (el-signal "void-function" (list function)))
               (return (cons (case op
                               ((:prog2 :defun :defmacro :defsubst :condition-case-unless-debug) 2)
                               (t 0))
                             (el-intern "many")))))
            ((functionp fn) (return (el-argument-arity fn (el-function-parameters fn))))
            ((el-guest-form-p fn "lambda")
             (unless (consp (cdr fn)) (el-signal "invalid-function" (list fn)))
             (return (el-argument-arity fn (second fn))))
            ((and (el-autoload-p fn) (eq fn (el-indirect function)))
             (el-load-autoload (el-check-symbol function) fn))
            (t (el-signal "invalid-function" (list function)))))))

(def-el "func-arity" (function) (el-function-arity function))

(el-defvar (el-intern "signal-hook-function") nil
           "If non-nil, call this function with the error symbol and data before handling a signal.")

(defun el-signal-hook ()
  (let* ((key (el-intern-literal "signal-hook-function"))
         (hook (el-cell key)))
    (when (and hook (not (eq hook *el-void*)))
      ;; A malformed hook cannot handle its own lookup or arity error.
      ;; Keep the live binding for nested signals from inside a valid hook.
      (setq key (el-variable-target key))
      (progv (list key) (list (el-binding-value key nil))
        (let* ((fn (el-function hook)) (arity (el-function-arity fn)))
          (when (or (> (car arity) 2)
                    (and (integerp (cdr arity)) (< (cdr arity) 2)))
            (el-signal "wrong-number-of-arguments" (list hook 2)))
          fn)))))

;; Wasm file functions are native even without GNU's .eln toolchain.
(def-el "native-comp-available-p" () nil)
(def-el "native-comp-function-p" (object) (not (null (el-native-function-info object))))
(def-el "byte-code-function-p" (object) (declare (ignore object)) nil)
(def-el "module-function-p" (object) (declare (ignore object)) nil)

(el-primitives :direct
 ("identity" (object) identity "Return OBJECT unchanged.")
 ("null" (object) null) ("not" (object) not)
 ("symbolp" (object) el-symbol-p) ("bare-symbol-p" (object) symbolp)
 ("remove-pos-from-symbol" (arg) el-remove-pos)
 ("bare-symbol" (sym) el-bare-symbol)
 ("symbol-value" (symbol) el-value)
 ("boundp" (symbol) el-default-boundp)
 ("fboundp" (symbol) el-fboundp)
 ("symbol-function" (symbol) el-symbol-function)
 ("get" (symbol propname) el-get)
 ("plist-get" (plist prop &optional predicate) el-plist-get)
 ("plist-member" (plist prop &optional predicate) el-plist-member)
 ("integerp" (object) integerp) ("floatp" (object) floatp) ("numberp" (object) numberp)
 ("number-or-marker-p" (object) numberp) ("integer-or-marker-p" (object) integerp)
 ("stringp" (object) el-string-p)
 ("consp" (object) consp) ("listp" (object) listp) ("atom" (object) atom)
 ("interpreted-function-p" (object) el-closure-p)
 ("closurep" (object) el-closure-p)
 ("eq" (obj1 obj2) el-eq) ("eql" (obj1 obj2) el-eql)
 ("cons" (car cdr) cons "Return a new cons cell with the given CAR and CDR."))

(el-primitives
 ("functionp" (object) el-function-p)
 ("set" (symbol newval) el-set)
 ("defvar-1" (symbol initvalue &optional docstring) el-defvar)
 ("defconst-1" (symbol initvalue &optional docstring) el-defconst)
 ("fset" (symbol definition) el-store-function)
 ("error-message-string" (error-descriptor) el-error-message-string)
 ("put" (symbol propname value) el-put)
 ("plist-put" (plist prop val &optional predicate) el-plist-put)
 ("documentation" (function &optional raw) el-documentation)
 ("number-to-string" (number) print-elisp))

;; FUNCALL receives evaluated arguments. Resolve its target here, after
;; any operand could have changed the binding. Use the same live entries
;; as named calls without packing and spreading the arguments twice.
(let ((sym (el-intern "funcall")))
  (el-install-primitive
   sym '(function &rest arguments)
   (lambda (&rest args)
     (unless args (el-signal "wrong-number-of-arguments" (list sym 0)))
     (el-primitive-result
      (let ((fn (car args)) (arguments (cdr args)))
        (cond ((null arguments) (funcall (el-function fn)))
              ((null (cdr arguments)) (funcall (el-unary-function fn) (first arguments)))
              ((null (cddr arguments))
               (funcall (el-binary-function fn) (first arguments) (second arguments)))
              (t (apply (el-function fn) arguments))))))
   "Call FUNCTION with ARGUMENTS."))

(def-el "apply" (function &rest arguments)
  "Call FUNCTION, spreading the final list argument. A sole list also supplies the function."
  ;; Preserve both the original APPLY and the actual callee designator.
  ;; In particular, a closure passed as an argument can have an old
  ;; installed name which now denotes a different layer of advice.
  (let ((*el-frames* (el-primitive-frames (list* t (el-intern "apply") function arguments))))
    (multiple-value-bind (name values) (el-spread-arguments function arguments)
      (let ((*el-frames* (cons (list* t name values) *el-frames*)))
        (el-apply-frame-body (el-function name) values)))))

(el-guarded-entries
 (el-register "car" '(list) #'car "Return the first element of LIST, or nil if LIST is empty.")
 ((x) (listp x) (car x)))
(el-guarded-entries
 (el-register "cdr" '(list) #'cdr "Return the tail of LIST, or nil if LIST is empty.")
 ((x) (listp x) (cdr x)))

;; Every arity is valid. Both the public wrapper and APPLY may receive
;; shared argument lists, so only the fixed entries can build directly.
(let ((fn (el-install-primitive (el-intern "list") '(&rest objects)
                                (lambda (&rest objects) (copy-list objects)))))
  (setf (gethash fn *el-list-entries*) #'copy-list
        (gethash fn *el-unary-entries*) (lambda (x) (list x))
        (gethash fn *el-binary-entries*) (lambda (x y) (list x y))))
(el-register-list "vector" 'objects
                  (lambda (objects) (el-sampled-sequence "vector" (coerce objects 'vector))))
(def-el "eval" (form &optional lexical) (eval-form form lexical))
(def-el "documentation-property" (symbol property &optional raw)
  (let* ((value (or (el-get symbol property)
                    (and (eq property (el-intern "variable-documentation"))
                         (el-get (el-variable-target symbol) property))))
         (external (integerp value))
         (doc (cond ((or (null value) external (el-string-p value)) value)
                    ((and (consp value) (integerp (cdr value))) nil)
                    (t (eval-form value)))))
    (if (or external (el-string-p doc)) (el-document-text doc raw) doc)))
(def-el "make-symbol" (name)
  (unless (el-string-p name) (el-wrong-type "stringp" name))
  ;; Preserve the guest representation on the private CL plist. A
  ;; unibyte name and a Latin-1 name can have identical CL characters.
  (let ((symbol (make-symbol (copy-seq (el-display-string name)))))
    (unless (stringp name) (setf (get symbol 'el-symbol-spelling) (copy-seq name)))
    symbol))
(def-el-direct "symbol-name" (symbol)
  ;; Aset must never be able to mutate CL's package index.
  (copy-seq (el-symbol-spelling (el-check-symbol symbol))))
(def-el-direct "special-variable-p" (symbol) (values (el-special-p (el-check-symbol symbol))))
(def-el "macroexpand" (form &optional environment) (el-macroexpand form environment))
(def-el "macroexpand-1" (form &optional environment) (el-macroexpand-1 form environment))
(def-el "throw" (tag value) (el-throw tag value))
(def-el "signal" (error-symbol &optional data)
  (el-signal-descriptor (if (consp error-symbol) error-symbol (cons error-symbol data)) t))
(def-el "add-variable-watcher" (symbol watch-function)
  (let ((sym (el-variable-target (el-writable-symbol symbol))))
    (unless *el-watchers* (setq *el-watchers* (make-hash-table :test 'eq)))
    (el-list-length (gethash sym *el-watchers*))
    (pushnew watch-function (gethash sym *el-watchers*) :test #'el-equal))
  nil)
(def-el "remove-variable-watcher" (symbol watch-function)
  (let* ((sym (el-variable-target symbol)) (list (and *el-watchers* (gethash sym *el-watchers*))))
    (when list
      (el-list-length list)
      (let ((rest (remove watch-function list :test #'el-equal)))
        (if rest (setf (gethash sym *el-watchers*) rest) (remhash sym *el-watchers*)))))
  nil)
(def-el-direct "get-variable-watchers" (symbol)
  (let ((sym (el-variable-target symbol)))
    (and *el-watchers* (not (member sym *el-notifying*)) (values (gethash sym *el-watchers*)))))

(defun el-detach-variable-alias (symbol)
  (remhash symbol *el-aliases*)
  (remhash symbol *el-globals*))

(def-el "internal-delete-indirect-variable" (symbol)
  (setq symbol (el-check-symbol symbol))
  (miricl-threads:without-interrupts
    (unless (gethash symbol *el-aliases*)
      (el-signal "error" (list "Cannot undeclare a variable that is not an alias" symbol)))
    (el-put symbol (el-intern "variable-documentation") nil)
    (el-detach-variable-alias symbol))
  symbol)

(defun el-unbind-built-in-error (symbol)
  (el-error "Built-in variable may not be unbound : ~A" (el-symbol-name (el-remove-pos symbol))))

(def-el "makunbound" (symbol)
  (let* ((name (el-writable-symbol symbol)) (sym (el-variable-target name)))
    (cond ((gethash name *el-aliases*) (el-detach-variable-alias name))
          ((el-built-in-variable-p sym)
           (el-notify-variable sym nil "makunbound")
           (el-unbind-built-in-error sym))
          ((or (boundp sym) (el-local-p sym) (and *el-locals* (gethash sym *el-automatic-locals*)))
           (el-set sym *el-void*))
          (t (el-notify-variable sym nil "makunbound") (remhash sym *el-globals*))))
  symbol)
(def-el "defvaralias" (new-alias base-variable &optional docstring)
  (setq new-alias (el-writable-symbol new-alias))
  (flet ((checked-base (&optional initial)
           (el-writable-symbol new-alias)
           (let ((base (el-variable-target (el-writable-symbol base-variable) new-alias)))
             (when (el-built-in-variable-p new-alias)
               (el-error "Cannot make a built-in variable an alias: ~A" (el-symbol-name new-alias)))
             (when (or (el-local-p new-alias) (and (not initial) (boundp new-alias)))
               (el-error "Cannot alias a bound local variable: ~A" new-alias))
             base)))
    ;; GNU checks the visible values before rejecting a LET binding
    ;; and before notifying the alias's watchers. A warning can exit.
    (let* ((base (checked-base t)) (current (el-cell base)) (old (el-cell new-alias)))
      (cond ((eq current *el-void*)
             ;; BIND fills the current binding without creating a local.
             (when (el-active-watchers base)
               (el-notify-variable base (unless (eq old *el-void*) old) "let"
                                   (and (or (el-local-p base) (gethash base *el-automatic-locals*))
                                        *el-buffer*))
               (setq base (checked-base t)))
             (when (and (eq old *el-void*) (el-built-in-variable-p base))
               (el-unbind-built-in-error base-variable))
             (let ((*el-locals* (and (el-local-p base) *el-locals*)))
               (if (and (eq old *el-void*) (null *el-locals*) (not (el-default-let-p base)))
                   (remhash base *el-globals*)
                   (el-store-variable base old))))
            ((and (not (eq old *el-void*)) (not (el-eq old current)))
             (let ((warning (el-intern "display-warning"))
                   (text (el-format-message "Overwriting value of `%s' by aliasing to `%s'"
                                            new-alias base-variable)))
               (if (el-fboundp warning)
                   (el-funcall warning (list (el-intern "defvaralias") (el-intern "losing-value")
                                             new-alias)
                               text)
                   ;; Standalone miriel has no warnings.el.
                   (el-funcall (el-intern "message") "%s" text))))))
    (when (and *el-watchers* (gethash new-alias *el-watchers*))
      (checked-base)
      (el-notify-variable new-alias base-variable "defvaralias"))
    ;; Either callback can redirect the base, even back to NEW-ALIAS.
    (miricl-threads:without-interrupts
      (let ((base (checked-base)))
        (when *el-watchers* (remhash new-alias *el-watchers*))
        (el-mark-special new-alias)
        (el-mark-special base-variable)
        (el-put new-alias (el-intern "variable-documentation")
                (or docstring (el-get base (el-intern "variable-documentation"))))
        (setf (gethash new-alias *el-aliases*) (el-check-symbol base-variable)))))
  (el-note-load new-alias)
  base-variable)
(def-el-direct "indirect-variable" (object)
  (if (el-symbol-p object) (el-variable-target object) object))
(def-el "variable-binding-locus" (variable)
  (let ((target (el-variable-target variable)))
    (cond ((el-local-p target) (el-funcall (el-intern "current-buffer")))
          ((and (member target *el-terminal-locals*) (el-default-boundp target))
           (el-funcall (el-intern "frame-terminal"))))))
(def-el-direct "default-value" (symbol) (let ((*el-locals* nil)) (el-value symbol)))
(def-el-direct "default-boundp" (symbol) (let ((*el-locals* nil)) (el-default-boundp symbol)))
(def-el "set-default" (symbol value) (el-set-default symbol value))

;; LET records the base symbol. A request through an alias has no saved
;; binding of its own and operates on the currently visible default.
(defun el-default-let-p (name)
  (and (boundp name)
       (or (not (el-local-binding-p (symbol-value name)))
           (not (eq (el-dynamic-cell name nil) *el-void*)))))

(def-el-direct "default-toplevel-value" (symbol)
  (let ((name (el-check-symbol symbol)))
    (cond ((el-constant-symbol-p name) name)
          ((el-default-let-p name)
           (unless (el-toplevel-boundp name) (el-signal "void-variable" (list symbol)))
           (values (gethash name *el-globals*)))
          (t (let ((*el-locals* nil)) (el-value name))))))
(def-el "set-default-toplevel-value" (symbol value)
  (let ((name (el-writable-symbol symbol value)))
    (when name
      (if (el-default-let-p name)
          (setf (gethash name *el-globals*) value)
          (el-set-default name value))))
  nil)
(def-el "special-form-p" (object) (el-special-form-p (el-indirect object)))
(def-el "macrop" (object)
  (multiple-value-bind (fn name) (el-indirect object)
    (cond ((null fn) (not (null (el-bootstrap-operator name))))
          ((el-macro-autoload-p fn) t)
          (t (el-guest-form-p fn "macro")))))
(def-el "fmakunbound" (symbol) (el-store-function symbol nil) symbol)
(def-el-direct "indirect-function" (object &optional noerror)
  (declare (ignore noerror))
  (values (el-indirect object)))
(def-el "defalias" (symbol definition &optional docstring)
  (el-fset symbol definition docstring) symbol)
(def-el-direct "symbol-plist" (symbol) (values (gethash (el-check-symbol symbol) *el-plists*)))
(def-el "setplist" (symbol plist)
  (el-list-length plist)
  (setf (gethash (el-check-symbol symbol) *el-plists*) plist))
(def-el-direct "nlistp" (object) (not (listp object)))
(def-el-direct "keywordp" (object)
  (and (el-symbol-p object) (el-keyword-p (el-remove-pos object))))
(def-el-direct "booleanp" (object) (or (el-eq object nil) (el-eq object t)))
(def-el-direct "arrayp" (object) (or (vectorp object) (el-char-table-p object)))
(def-el-direct "sequencep" (object)
  (or (vectorp object) (listp object) (el-char-table-p object)))
(defun el-vector-p (object)
  (and (vectorp object) (not (el-string-p object)) (not (bit-vector-p object))))
(el-primitives :direct
 ("vectorp" (object) el-vector-p)
 ("bool-vector-p" (object) bit-vector-p)
 ("hash-table-p" (table) hash-table-p))
(def-el "make-bool-vector" (length initial)
  (unless (typep length '(integer 0 *)) (el-wrong-type "wholenump" length))
  (el-sampled-sequence "make-bool-vector"
    (make-array length :element-type 'bit :initial-element (if initial 1 0))))
(el-register-list "bool-vector" 'objects
                  (lambda (objects) (map 'bit-vector (lambda (item) (if item 1 0)) objects)))

(defun el-bool-vector-length (v)
  (if (bit-vector-p v) (length v) (el-wrong-type "bool-vector-p" v)))

(defun el-check-bool-vectors (a b &optional dest)
  (let ((n (el-bool-vector-length a)) (m (el-bool-vector-length b))
        (d (and dest (el-bool-vector-length dest))))
    (unless (and (= n m) (or (not d) (= n d)))
      (el-signal "wrong-length-argument" (if d (list n m d) (list n m))))
    n))

(defun el-bool-set (function op a b dest)
  ;; GNU data.c returns nil if an existing destination already holds
  ;; the result. Check before writing, since DEST may be an operand.
  (let ((n (el-check-bool-vectors a b dest)))
    (when (or (null dest)
              (loop for i below n
                    thereis (/= (aref dest i) (boole op (aref a i) (aref b i)))))
      (funcall function a b dest))))

(def-el "bool-vector-exclusive-or" (a b &optional c) (el-bool-set #'bit-xor boole-xor a b c))
(def-el "bool-vector-intersection" (a b &optional c) (el-bool-set #'bit-and boole-and a b c))
(def-el "bool-vector-union" (a b &optional c) (el-bool-set #'bit-ior boole-ior a b c))
(def-el "bool-vector-set-difference" (a b &optional c) (el-bool-set #'bit-andc2 boole-andc2 a b c))
(def-el "bool-vector-subsetp" (a b)
  ;; data.c also reports B as the destination on a length mismatch.
  (loop for i below (el-check-bool-vectors a b b) always (<= (aref a i) (aref b i))))
(def-el "bool-vector-not" (a &optional b)
  (el-check-bool-vectors a (or b a))
  (bit-not a b))
(def-el "bool-vector-count-population" (a)
  (el-bool-vector-length a)
  (count 1 a))
(def-el "bool-vector-count-consecutive" (a b i)
  (let ((n (el-bool-vector-length a)))
    (unless (and (typep i 'fixnum) (>= i 0)) (el-wrong-type "wholenump" i))
    (when (> i n) (el-signal "args-out-of-range" (list a i)))
    (- (or (position (if b 0 1) a :start i) n) i)))
(defun el-character-p (object) (typep object '(integer 0 #x3fffff)))
(def-el "characterp" (object &optional ignore)
  (declare (ignore ignore)) (el-character-p object))
(def-el-direct "char-or-string-p" (object)
  (or (el-string-p object) (el-character-p object)))
(defun el-type-of (object)
  (cond ((el-symbol-with-pos-p object) (el-intern (if (el-positions-enabled-p) "symbol" "symbol-with-pos")))
        ((el-record-object-p object) (el-record-type object))
        ((el-obarray-p object) (el-intern "obarray"))
        ((el-string-p object) (el-intern "string"))
        ((bit-vector-p object) (el-intern "bool-vector"))
        ((functionp object) (el-intern (if (el-closure-p object) "interpreted-function" "subr")))
        ((gethash (type-of object) *el-struct-types*))
        (t (el-intern (typecase object
                        (integer "integer") (float "float") (symbol "symbol") (cons "cons")
                        (string "string") (vector "vector")
                        (hash-table "hash-table") (t "object"))))))
(el-primitives ("type-of" (object) el-type-of))
(def-el "cl-type-of" (object)
  (cond ((null object) (el-intern "null"))
        ((eq object t) (el-intern "boolean"))
        ((el-symbol-with-pos-p object) (el-intern "symbol-with-pos"))
        ((integerp object)
         (el-intern (if (<= most-negative-fixnum object most-positive-fixnum) "fixnum" "bignum")))
        ((el-special-form-p object) (el-intern "special-form"))
        ((el-native-subr-info object) (el-intern "native-comp-function"))
        ((and (functionp object) (gethash object *el-primitives*)) (el-intern "primitive-function"))
        (t (let ((type (el-type-of object)))
             (if (and (el-record-object-p type) (> (el-record-length type) 1))
                 (el-record-aref type 1) type)))))

(def-el-direct "car-safe" (object) (when (consp object) (car object)))
(def-el-direct "cdr-safe" (object) (when (consp object) (cdr object)))
(def-el "setcar" (cell newcar) (setf (car cell) newcar))
(def-el "setcdr" (cell newcdr) (setf (cdr cell) newcdr))
(def-el "make-list" (length init)
  (el-sampled-sequence "make-list" (make-list length :initial-element init)))
(def-el "make-vector" (length init)
  (el-sampled-sequence "make-vector" (make-array length :initial-element init)))

(defun el-nthcdr (n list)
  (unless (integerp n) (el-wrong-type "integerp" n))
  (let ((tail list) (slow list))
    ;; Floyd's two cursors also handle non-cyclic prefixes. At a meeting
    ;; after 2k links, k is a multiple of the period, so even a bignum
    ;; index needs at most k-1 further links.
    (loop for i from 1 to n do
      (unless (consp tail)
        (when tail (el-wrong-type "listp" list))
        (return))
      (setq tail (cdr tail))
      (when (evenp i)
        (setq slow (cdr slow))
        (when (eq slow tail)
          (loop repeat (mod n (ash i -1)) do (setq tail (cdr tail)))
          (return))))
    tail))

(def-el "nth" (n list) (car (el-nthcdr n list)))
(def-el "nthcdr" (n list) (el-nthcdr n list))
(def-el "take" (n list)
  (unless (integerp n) (el-wrong-type "integerp" n))
  (loop repeat n while list
        do (unless (consp list) (el-wrong-type "listp" list))
        collect (pop list)))
(def-el "ntake" (n list)
  (unless (integerp n) (el-wrong-type "integerp" n))
  (when (plusp n)
    (let ((tail (el-nthcdr (1- n) list)))
      (cond ((consp tail) (setf (cdr tail) nil))
            (tail (el-wrong-type "listp" list))))
    list))
(def-el "safe-length" (list) (el-list-length list t))
(def-el "proper-list-p" (object)
  (handler-case (el-list-length object) (elisp-error () nil)))

;; An editor supplies the current position, signals for a detached marker,
;; and returns NIL for any other object. Standalone miriel has no markers.
(defvar *el-marker-number* nil)

(defun el-marker-argument (value predicate)
  (or (and *el-marker-number* (funcall *el-marker-number* value))
      (el-wrong-type predicate value)))

(defun el-number-or-marker (value)
  (if (realp value) value (el-marker-argument value "number-or-marker-p")))

(defun el-integer-or-marker (value)
  (if (integerp value) value (el-marker-argument value "integer-or-marker-p")))

;; Integer sums, differences and products promote exactly. Other real
;; operands can trigger a floating-point trap at SAFETY 3.
(defun el-real-arithmetic (op x y)
  (handler-case (funcall op x y)
    (arithmetic-error () (el-signal "arith-error" nil))))

;; Convert arguments as they are consumed. APPLY can share its list with
;; the caller, so never replace a marker in the argument list itself.
(defmacro el-arithmetic (op args check identity &optional doc)
  `(el-guarded-entries
    (def-el ,(string-downcase (symbol-name op)) (&rest ,args)
      ,@(when doc (list doc))
      (if ,args
          (let ((value (,check (car ,args))))
            ,@(when (eq op '-) `((unless (cdr ,args) (setq value (- value)))))
            (dolist (x (cdr ,args) value)
              (setq value (,op value (,check x)))))
          ,identity))
    ((x) :integers ,(if (eq op '-) '(- x) 'x))
    ,(if (eq check 'el-number-or-marker)
         `((x y) (and (realp x) (realp y))
           (if (and (integerp x) (integerp y)) (,op x y)
               (el-real-arithmetic #',op x y)))
         `((x y) :integers (,op x y)))))

(el-arithmetic + numbers el-number-or-marker 0 "Return the sum of NUMBERS.")
(el-arithmetic - numbers el-number-or-marker 0)
(el-arithmetic * numbers el-number-or-marker 1 "Return the product of NUMBERS.")
(el-arithmetic logand integers el-integer-or-marker -1)
(el-arithmetic logior integers el-integer-or-marker 0)
(el-arithmetic logxor integers el-integer-or-marker 0)

(el-guarded-entries (el-register "ash" '(integer count) #'ash) ((x y) :integers (ash x y)))
(el-guarded-entries (el-register "abs" '(number) #'abs) ((x) :integers (abs x)))
(el-guarded-entries (el-register "lognot" '(integer) #'lognot) ((x) :integers (lognot x)))
(el-guarded-entries (el-register "logcount" '(integer) #'logcount) ((x) :integers (logcount x)))
(el-guarded-entries (def-el "1+" (number) (1+ (el-number-or-marker number)))
                    ((x) :integers (1+ x)))
(el-guarded-entries (def-el "1-" (number) (1- (el-number-or-marker number)))
                    ((x) :integers (1- x)))

;; Route zero divisors and nonintegers through the general wrapper.
;; TRUNCATE also returns a remainder, so keep only the quotient for /.
(defun el-nonzero-integer-p (x)
  (and (integerp x) (not (zerop x))))

(el-guarded-entries
 (def-el "/" (number &rest divisors)
   "Divide in order. With only integer arguments truncate towards zero."
   (let ((value (el-number-or-marker number)))
     (cond ((null divisors) (if (floatp value) (/ value) (truncate 1 value)))
           ((or (floatp value) (some #'floatp divisors))
            (setq value (float value 1d0))
            (dolist (x divisors value) (setq value (/ value (el-number-or-marker x)))))
           (t (dolist (x divisors value) (setq value (truncate value (el-number-or-marker x))))))))
 ((x) (el-nonzero-integer-p x) (values (truncate 1 x)))
 ((x y) (and (integerp x) (el-nonzero-integer-p y)) (values (truncate x y))))
(def-el "float" (number) (float number 1d0))
(el-guarded-entries
 (def-el "%" (x y) (rem (el-integer-or-marker x) (el-integer-or-marker y)))
 ((x y) (and (integerp x) (el-nonzero-integer-p y)) (rem x y)))

(defun el-float-mod (x y)
  ;; GNU fmod_float takes the truncating remainder and then adjusts
  ;; its sign. An exact quotient avoids rounding before the remainder.
  (let ((a (float x 1d0)) (b (float y 1d0)))
    (cond ((el-nan-p a) a)
          ((el-nan-p b) b)
          ((or (el-infinite-p a) (zerop b)) (el-nan))
          (t (let ((r (if (el-infinite-p b) a
                          (float (rem (rational a) (rational b)) 1d0))))
               (cond ((zerop r) (float-sign a 0d0))
                     ((if (minusp b) (plusp r) (minusp r)) (+ r b))
                     (t r)))))))

(el-guarded-entries
 (def-el "mod" (x y)
   (let ((a (el-number-or-marker x)) (b (el-number-or-marker y)))
     (if (or (floatp a) (floatp b)) (el-float-mod a b)
         (mod a b))))
 ((x y) (and (integerp x) (el-nonzero-integer-p y)) (mod x y)))

;; A string seed selects a repeatable, Emacs-local stream. With no
;; explicit seed keep using the runtime's host-initialized stream.
(defvar *el-random-state* nil)

(defun el-seeded-state (string)
  ;; Fold internal octets as GNU Emacs does in sysdep.c:seed_random.
  ;; The runtime accepts its own four-word random-state reader syntax.
  ;; Only the unsigned seed, never user text, is interpolated.
  (let ((bytes (if (el-byte-string-p string) string (el-utf8-encode string :internal)))
        (seed 0) (*read-eval* nil) (*read-base* 10))
    (loop for byte across bytes for i from 0 do
      (setq seed (logxor seed (ash byte (* 8 (mod i 4))))))
    (read-from-string (format nil "#S(CL:RANDOM-STATE 1 ~D 2 3)" seed))))

(def-el "random" (&optional limit)
  (cond ((eq limit t) (setq *el-random-state* (make-random-state t)))
        ((el-string-p limit) (setq *el-random-state* (el-seeded-state limit)))
        ((and (integerp limit) (not (plusp limit)))
         (el-signal "args-out-of-range" (list limit))))
  (let ((state (or *el-random-state* *random-state*)))
    (if (integerp limit) (random limit state)
        (+ most-negative-fixnum (random (- (1+ most-positive-fixnum) most-negative-fixnum) state)))))

(defun el-extremum (number numbers maximum)
  (let ((value (el-number-or-marker number)))
    (dolist (x numbers value)
      (let ((other (el-number-or-marker x)))
        (when (el-nan-p other) (return other))
        (when (if maximum (> other value) (< other value)) (setq value other))))))

(el-guarded-entries (def-el "max" (number &rest numbers) (el-extremum number numbers t))
                    ((x) :integers x) ((x y) :integers (if (> y x) y x)))
(el-guarded-entries (def-el "min" (number &rest numbers) (el-extremum number numbers nil))
                    ((x) :integers x) ((x y) :integers (if (< y x) y x)))
(el-guarded-entries
 (def-el "/=" (num1 num2) (/= (el-number-or-marker num1) (el-number-or-marker num2)))
 ((x y) :integers (/= x y)))

(defmacro el-comparisons (&rest names)
  `(progn ,@(loop for op in names collect
                 `(el-guarded-entries
                   (def-el ,(symbol-name op) (number &rest numbers)
                     ;; A single argument needs no comparison or position.
                     (when numbers (setq number (el-number-or-marker number)))
                     ;; Ordered comparisons with NaN are false. In particular
                     ;; CL may implement <= and >= by negating > and <.
                     (loop for x in numbers for other = (el-number-or-marker x) always
                       (and ,@(when (member op '(<= >=))
                                '((not (el-nan-p number)) (not (el-nan-p other))))
                            (,op number other)
                            (progn (setf number other) t))))
                   ((x y) :integers (,op x y))))))
(el-comparisons = < > <= >=)

(defun el-resolve-modifiers (character)
  (unless (typep character 'fixnum) (el-wrong-type "fixnump" character))
  ;; Only ASCII can absorb Shift and Control. Keep the remaining
  ;; modifiers in their ordinary event positions, including Meta.
  (let ((code (logandc2 character #x0fc00000)) (bits (logand character #x0fc00000)))
    (when (<= 0 code 127)
      (when (and (logbitp 25 bits) (or (<= code 32) (<= 65 code 90) (<= 97 code 122)))
        (when (<= 97 code 122) (decf code 32))
        (setq bits (logandc2 bits (ash 1 25))))
      (when (and (logbitp 26 bits) (or (= code 32) (<= 63 code 95) (<= 97 code 122)))
        (setq code (if (= code 63) 127 (logand code 31))
              bits (logandc2 bits (ash 1 26)))))
    (logior code bits)))
(el-primitives ("char-resolve-modifiers" (char) el-resolve-modifiers))

(defun el-character (n)
  (when (el-nonscalar-p (el-check-char-code n))
    (el-error "Emacs character #x~X cannot be represented in Unicode text" n))
  (code-char n))

(defun el-string-name (x)
  (cond ((el-string-p x) (el-string-data x)) ((el-symbol-p x) (el-symbol-name (el-check-symbol x)))
        (t (el-wrong-type "stringp" x))))

(defun el-string (x)
  ;; Only request a CL string at boundaries that require scalar text.
  (setq x (el-string-data x))
  (cond ((stringp x) x) ((el-byte-string-p x) (map 'string #'code-char x))
        ((el-wide-string-p x) (map 'string #'el-character x))
        (t (el-string-name x))))

(defun el-display-code (code)
  ;; The host needs one scalar per character, even for an Emacs code
  ;; that has no Unicode mapping. Only the displayed copy is lossy.
  (if (el-nonscalar-p code) #xfffd code))

(defun el-display-string (text)
  (setq text (el-string-data text))
  (if (el-wide-string-p text)
      (map 'string (lambda (c) (code-char (el-display-code c))) text)
      (el-string text)))

(defun el-string-code (text i &optional fold)
  (let ((n (if (stringp text) (char-code (char text i)) (aref text i))))
    (if (and fold (not (el-nonscalar-p n))) (char-code (char-upcase (code-char n))) n)))

;; Read as multibyte text, preserving raw unibyte characters as distinct
;; from Latin-1.  Punctuation scanners only need the ASCII part.
(defun el-multibyte-element (string element)
  (cond ((characterp element) (char-code element))
        ((and (>= element 128) (el-byte-string-p string)) (+ #x3fff00 element))
        (t element)))

(defun el-multibyte-code (s i) (el-multibyte-element s (aref s i)))

(defun el-string-punctuation (s)
  (setq s (el-string-data s))
  (if (stringp s) s
      (map 'string (lambda (x) (code-char (if (< x 128) x 0))) s)))

(defun el-string-equal (a b &optional fold)
  (setq a (el-string-data a) b (el-string-data b))
  (when (and (stringp a) (stringp b))
    (return-from el-string-equal (if fold (string-equal a b) (string= a b))))
  (if (or (el-wide-string-p a) (el-wide-string-p b))
      (let ((left (el-string-name a)) (right (el-string-name b))
            (bytes (or (el-byte-string-p a) (el-byte-string-p b))))
        (and (= (length left) (length right))
             (loop for i below (length left)
                   for c = (el-string-code left i fold)
                   always (and (or (not bytes) (< c 128)) (= c (el-string-code right i fold))))))
      (let ((left (el-string a)) (right (el-string b)))
        (and (funcall (if fold #'string-equal #'string=) left right)
             (or (eq (el-byte-string-p a) (el-byte-string-p b))
                 (every (lambda (c) (< (char-code c) 128)) left))))))

(defun el-string-less (a b)
  (setq a (el-string-data a) b (el-string-data b))
  (when (and (stringp a) (stringp b))
    (return-from el-string-less (not (null (string< a b)))))
  (if (or (el-wide-string-p a) (el-wide-string-p b))
      (let ((left (el-string-name a)) (right (el-string-name b)))
        (loop for i below (min (length left) (length right))
              for c = (el-string-code left i) for d = (el-string-code right i)
              unless (= c d) return (< c d)
              finally (return (< (length left) (length right)))))
      (not (null (string< (el-string a) (el-string b))))))

;; Exposed property lists can have been mutated since they were stored.
(defun el-check-property-list (plist)
  (when (oddp (el-list-length plist)) (el-error "Odd length text property list")))

(defun el-same-properties-p (a b &optional compare-values)
  (or (eq a b)
      (and a b (= (el-list-length a) (el-list-length b))
           (loop for (key value) on a by #'cddr
                 for entry = (el-plist-member b key)
                 always (and entry (if compare-values (el-equal value (cadr entry))
                                       (el-eq value (cadr entry))))))))

(defun el-equal-string-properties (x y)
  ;; Walk both sets of boundaries from the end. Adjacent runs can
  ;; contain equal property values without having the same extent.
  (let ((left (el-string-runs x)) (right (el-string-runs y)))
    (loop while (or left right) do
      (unless (el-same-properties-p (cdar left) (cdar right) t) (return nil))
      (let ((a (or (caar left) 0)) (b (or (caar right) 0)))
        (when (>= a b) (pop left))
        (when (>= b a) (pop right)))
      finally (return t))))

;; Object kinds outside the core expose just their comparable components.
;; Keep them in the same traversal so cycles through their contents terminate.
(defvar *el-equal-components* (make-hash-table :test 'eq))

(defun el-closure-components (fn)
  (let ((info (el-lambda-info fn)))
    (list (getf info :args) (getf info :source-body) (getf info :context)
          (el-reflect-environment (getf info :env))
          (getf info :doc) (getf info :interactive) (getf info :declarations)
          (getf info :specials))))

(defun el-equal (a b &optional properties)
  ;; Return true for a match, leave compounds for the worklist and
  ;; end the comparison immediately on a definite mismatch.
  (macrolet ((simple-match-p (x y)
               `(cond ((eql ,x ,y) t)
                      ((and (symbolp ,x) (symbolp ,y)) (return-from el-equal nil))
                      ((or (symbolp ,x) (symbolp ,y))
                       (or (el-position-eq ,x ,y) (return-from el-equal nil)))
                      ((or (numberp ,x) (numberp ,y)) (return-from el-equal nil))
                      ((el-symbol-with-pos-p ,x)
                       (or (and (el-symbol-with-pos-p ,y)
                                (eq (el-symbol-with-pos-symbol ,x) (el-symbol-with-pos-symbol ,y))
                                (or (= (el-symbol-with-pos-pos ,x) (el-symbol-with-pos-pos ,y))
                                    (el-positions-enabled-p)))
                           (return-from el-equal nil))))))
    (loop with todo and seen
          for components = nil
          unless (eq a b)
            ;; Skip one matching CAR at most. Simple dotted pairs need
            ;; no worklist and circular tails still reach SEEN.
            do (when (and (consp a) (consp b)
                          (let ((x (car a)) (y (car b))) (simple-match-p x y)))
                 (setq a (cdr a) b (cdr b)))
               (cond ((simple-match-p a b))
                     ((or (el-string-p a) (el-string-p b))
                      (unless (and (el-string-p a) (el-string-p b) (el-string-equal a b)
                                   (or (not properties) (el-equal-string-properties a b)))
                        (return-from el-equal nil)))
                     ((or (bit-vector-p a) (bit-vector-p b))
                      (unless (equal a b) (return-from el-equal nil)))
                     ((or (and (consp a) (consp b))
                          (and (el-record-object-p a) (el-record-object-p b)
                               (setq components #'el-record-components))
                          ;; Keep opaque callables identity-only. Captures can
                          ;; point back to the closure, so use the same worklist
                          ;; as for circular lists, vectors and records.
                          (and (functionp a) (functionp b)
                               (getf (el-lambda-info a) :source-body)
                               (getf (el-lambda-info b) :source-body)
                               (setq components #'el-closure-components))
                          (and (vectorp a) (vectorp b) (not (stringp b)) (= (length a) (length b)))
                          (and (eq (type-of a) (type-of b))
                               (setq components (gethash (type-of a) *el-equal-components*))))
                      (unless seen (setf seen (make-hash-table :test 'eq)))
                      (unless (member b (gethash a seen) :test #'eq)
                        (push b (gethash a seen))
                        (cond (components
                               (push (cons (funcall components a) (funcall components b)) todo))
                              ((consp a)
                               (push (cons (cdr a) (cdr b)) todo)
                               (push (cons (car a) (car b)) todo))
                              (t (loop for i below (length a)
                                       do (push (cons (aref a i) (aref b i)) todo))))))
                     (t (return-from el-equal nil)))
          do (unless todo (return t))
             (let ((task (pop todo)))
               (setq a (car task) b (cdr task))))))

(el-primitives ("equal" (obj1 obj2) el-equal))
(def-el "equal-including-properties" (obj1 obj2) (el-equal obj1 obj2 t))

;;; Guest hash tests also account for positioned symbols. Always hash
;;; their bare name so changing the dynamic binding preserves the bucket.
(defun el-identity-hash (key)
  (cond ((or (numberp key) (symbolp key)) (sxhash key))
        ((consp key) (sxhash 'cons))
        ((vectorp key) (sxhash 'vector))
        ((el-symbol-with-pos-p key) (sxhash (el-symbol-with-pos-symbol key)))
        (t (sxhash (type-of key)))))

(defun el-hash-part (key depth)
  ;; Follow fns.c's SXHASH_MAX_DEPTH and SXHASH_MAX_LEN. Sample the
  ;; remaining list tail as a nested object too. A fixed traversal
  ;; gives equal hashes regardless of sharing, even for cycles.
  (let ((count (if (< depth 3) 7 0)))
    (flet ((mix (hash item)
             (logxor (ash hash -1) (el-hash-part item (1+ depth)))))
      (cond ((and (consp key) (plusp count))
             (loop with h = (sxhash 'cons) repeat count while (consp key)
                   do (setq h (mix h (pop key)))
                   ;; Include NIL so a positioned NIL has the same hash.
                   finally (return (mix h key))))
            ((el-string-p key)
             ;; A slice of a wide string can compare equal to plain Unicode text.
             (setq key (el-string-data key))
             (if (and (el-wide-string-p key) (some #'el-nonscalar-p key))
                 (loop with h = (sxhash (length key)) for c across key
                       do (setf h (logxor (ash h -1) c))
                       finally (return h))
                 (sxhash (el-string key))))
            ((vectorp key)
             (loop with h = (sxhash (length key)) for i below (min count (length key))
                   do (setq h (mix h (aref key i)))
                   finally (return h)))
            (t (el-identity-hash key))))))

(defun el-equal-hash (key)
  (el-hash-part key 0))

(defun el-text-property-hash (plist)
  ;; EL-SAME-PROPERTIES-P ignores order and compares values with EQUAL.
  (el-check-property-list plist)
  (loop with hash = 0 for (key value) on plist by #'cddr
        do (setq hash (logxor hash (ash (el-equal-hash key) -1) (el-equal-hash value)))
        finally (return hash)))

(miricl-core:define-hash-table-test (el-intern "eq") #'el-eq #'el-identity-hash)
(miricl-core:define-hash-table-test (el-intern "equal") #'el-equal #'el-equal-hash)

;; miricl passes only the keys to a hash test. Bind the table at each
;; access and protect it only while calling the user's hash or comparison
;; function. Nested reads and other threads can have overlapping calls.
(defvar *el-hash-owner* nil)
(defvar *el-hash-callbacks* nil)

(defun el-hash-callback (function &rest keys)
  (let ((entry (list *el-hash-owner*)))
    (unwind-protect
         (progn
           (miricl-threads:without-interrupts (push entry *el-hash-callbacks*))
           (apply #'el-funcall function keys))
      (miricl-threads:without-interrupts
        (setq *el-hash-callbacks* (delete entry *el-hash-callbacks*))))))

(defun el-check-mutable-hash-table (table)
  (when (assoc table *el-hash-callbacks*)
    (el-signal "error" (list "hash table test modifies table" table))))

(def-el "define-hash-table-test" (name test-fn hash-fn)
  (setq name (el-check-symbol name))
  (when (member name (mapcar #'el-intern '("eq" "eql" "equal" "nil" "t")))
    (el-error "Cannot redefine built-in hash test ~A" (el-symbol-name name)))
  (miricl-core:define-hash-table-test
   name (lambda (x y) (el-hash-callback test-fn x y))
   ;; Like fns.c's hashfn_user_defined, hash non-fixnum results by
   ;; contents. GNU profiler.el returns a symbol or closure code here.
   (lambda (x)
     (let ((hash (el-hash-callback hash-fn x)))
       (logand most-positive-fixnum (if (typep hash 'fixnum) hash (el-equal-hash hash))))))
  (el-put name (el-intern "hash-table-test") (list test-fn hash-fn)))

(defun el-options (args names)
  (let ((keys (mapcar #'el-intern names)))
    (loop for tail on args by #'cddr
          unless (and (cdr tail) (member (car tail) keys :test #'el-eq))
            do (el-error "Invalid keyword arguments ~A" (print-elisp args)))))

(defun el-option (args name &optional default)
  (let ((tail (el-plist-member args (el-intern name))))
    (if tail (cadr tail) default)))

;; Keep the native hash table as the index. Its Elisp layout lives
;; exactly as long as that table, including across saved images.
(defvar *el-hash-layouts* nil)

(defun el-hash-layout (table)
  (and *el-hash-layouts* (gethash table *el-hash-layouts*)))

(defun el-register-hash-layout (table layout)
  (unless *el-hash-layouts*
    (setq *el-hash-layouts* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
  (setf (gethash table *el-hash-layouts*) layout)
  table)

;; Although order is unspecified, map.el and hierarchy.el observe GNU's
;; enumeration by slot number. Keep those slots independent of hash bucket
;; placement and resizing. Each live slot is the original key/value pair.
;; A vacant slot links to the next vacant index, most recently freed first.
(defstruct el-hash-order (slots (make-array 0 :adjustable t :fill-pointer 0)) free)

(defun el-ordered-put (key value table order)
  (miricl-threads:without-interrupts
    (let ((slots (el-hash-order-slots order)) (index (gethash key table)))
      (if index
          (setf (cdr (aref slots index)) value)
          (let ((free (el-hash-order-free order)) (entry (cons key value)))
            (if free
                (setf (gethash key table) free
                      (el-hash-order-free order) (aref slots free)
                      (aref slots free) entry)
                (let ((i (vector-push-extend nil slots)))
                  (unwind-protect
                       (setf (gethash key table) i (aref slots i) entry)
                    (unless (aref slots i) (vector-pop slots))))))))
    value))

;; The host collects the opaque objects. Keep one registration per object
;; even when several share a callback. Both the registry and the weak table
;; participate in normal image save/restore.
(defstruct el-finalizer)
(setf (gethash 'el-finalizer *el-struct-types*) (el-intern "finalizer"))
(defvar *el-finalizers* nil)
(defvar *el-finalizer-objects* nil)

(def-el "make-finalizer" (function)
  "Call FUNCTION once after the returned finalizer becomes unreachable."
  (unless (el-function-p function) (el-wrong-type "functionp" function))
  (unless (js:available-p) (el-error "Finalizers require JavaScript"))
  (let ((object (make-el-finalizer)) (entry (list function)))
    (miricl-threads:without-interrupts
      (unless *el-finalizer-objects*
        (setq *el-finalizer-objects* (js:make-weak-hash-table :test 'eq :weakness :value)))
      (setf (gethash entry *el-finalizer-objects*) object)
      (push entry *el-finalizers*))
    object))

(defun el-run-finalizers ()
  ;; Detach the entire ready set before calling Lisp. Callbacks can fail,
  ;; reenter the editor or create more finalizers.
  (when *el-finalizers*
    (let ((ready nil))
      (miricl-threads:without-interrupts
        (setq *el-finalizers*
              (delete-if (lambda (entry)
                           (unless (gethash entry *el-finalizer-objects*)
                             (push (car entry) ready)))
                         *el-finalizers*)))
      (el-with-inhibited-quit
        (dolist (function ready)
          (handler-case (el-funcall function)
            (elisp-error (condition)
              (el-funcall (el-intern "message") "finalizer failed: %S"
                          (el-error-descriptor condition)))))))))

(defun el-weak-options (table)
  ;; A weak table owns (test weakness fixnums value-links). Its ephemerons
  ;; must point at the actual keys and values, never at strong slot records.
  (let ((layout (el-hash-layout table)))
    (and (consp layout) layout)))

(defun el-weak-both-p (options)
  (eq (cadr options) :key-and-value))

;; Elisp fixnums are always live, even when represented by separate
;; boxes. All three guest tests agree on these keys. Store them by
;; value under the table's own ephemeron, keeping weak values weak.
(defun el-weak-fixnums (key options &optional insert)
  (when (and options (integerp key) (typep key 'fixnum))
    (or (third options)
        (when insert
          (setf (third options)
                (if (member (cadr options) '(:key :key-or-value))
                    (make-hash-table :test 'eql)
                    (miricl-js:make-weak-hash-table :test 'eql :weakness :value)))))))

(defun el-make-hash-table (&rest keyword-args)
  (el-options keyword-args '(":test" ":size" ":weakness" ":purecopy" ":rehash-size" ":rehash-threshold"))
  (let* ((name (el-check-symbol (el-option keyword-args ":test" (el-intern "eql"))))
         (size (el-option keyword-args ":size" 0))
         (weak (el-option keyword-args ":weakness"))
         (test (cond ((eq name (el-intern "eql")) 'eql)
                     ((eq name (el-intern "eq")) (if weak 'eq name))
                     ((or (eq name (el-intern "equal")) (el-get name (el-intern "hash-table-test"))) name)
                     (t (el-error "Invalid hash test ~A" (print-elisp name))))))
    (unless (and (integerp size) (>= size 0)) (el-wrong-type "natnump" size))
    (if weak
        (let ((weakness (cond ((el-eq weak (el-intern "key")) :key)
                              ((el-eq weak (el-intern "value")) :value)
                              ((el-eq weak (el-intern "key-or-value")) :key-or-value)
                              ((or (el-eq weak t) (el-eq weak (el-intern "key-and-value"))) :key-and-value))))
          (unless (and weakness (or (member test '(eq eql)) (eq test (el-intern "equal"))))
            (el-error "Expected key, value, key-or-value or key-and-value weakness and eq, eql or equal"))
          (unless (js:available-p) (el-error "Weak hash tables require JavaScript"))
          ;; For key-or-value, each endpoint keeps the pair alive through
          ;; its own ephemeron. A cycle with no external roots can die.
          ;; Only the primary table participates in reads and enumeration.
          (let* ((comparison (if (eq test 'eql) 'eql 'eq))
                 (table (miricl-js:make-weak-hash-table
                         :test comparison :size size
                         :weakness (if (eq weakness :value) :value :key)))
                 (links (when (eq weakness :key-or-value)
                          (miricl-js:make-weak-hash-table
                           :test comparison :size size :weakness :value))))
            (el-register-hash-layout table (list name weakness nil links))))
        (let ((table (make-hash-table :test test :size size)))
          ;; User hash and equality functions can have side effects. Keep
          ;; their single native probe and callback mutation checks.
          (if (and (js:available-p)
                   (or (eq test 'eql) (eq test (el-intern "eq")) (eq test (el-intern "equal"))))
              (el-register-hash-layout table (make-el-hash-order))
              table)))))

(defun el-hash-test (table)
  (let ((name (hash-table-test table)))
    (case name
      (eq (or (car (el-weak-options table)) (el-intern "eq")))
      (eql (el-intern "eql"))
      (otherwise name))))

(defun el-maphash (function table &optional (layout (el-hash-layout table)))
  (if (el-hash-order-p layout)
      (loop for entry across (el-hash-order-slots layout)
            when (consp entry) do (funcall function (car entry) (cdr entry)))
      (progn
        (if (el-weak-both-p layout)
            (maphash (lambda (k slot)
                       (multiple-value-bind (v live) (gethash nil slot)
                         (if live (funcall function k v) (remhash k table))))
                     table)
            (maphash function table))
        (when (third layout) (maphash function (third layout))))))

(defun el-hash-count (table)
  (let ((options (el-weak-options table)))
    (if (el-weak-both-p options)
        (let ((count 0))
          (el-maphash (lambda (k v) (declare (ignore k v)) (incf count)) table options)
          count)
        (+ (hash-table-count table) (if (third options) (hash-table-count (third options)) 0)))))

(defun el-hash-match (key table options &optional (default nil lookup))
  ;; Only weak tables and host EQL can miss a guest match. An update
  ;; must keep the original key, including a weak reference to it.
  (let* ((weak (car options))
         (equal (and weak (eq weak (el-intern-literal "equal")))))
    (when (and (or equal
                   (and (or (symbolp key) (el-symbol-with-pos-p key))
                        (or weak (eq (hash-table-test table) 'eql))
                        (el-positions-enabled-p)))
               (or lookup (not (nth-value 1 (gethash key table)))))
      (el-maphash (lambda (k v)
                    (when (if equal (el-equal k key) (el-eq k key))
                      (return-from el-hash-match (if lookup (values v t) k))))
                  table)))
  (if lookup (values default nil) key))

(defun el-gethash (key table &optional default)
  (let* ((*el-hash-owner* table)
         (layout (el-hash-layout table))
         (options (and (consp layout) layout))
         (fixnums (el-weak-fixnums key options)))
    (when fixnums (return-from el-gethash (gethash key fixnums default)))
    (multiple-value-bind (value found) (gethash key table)
      (cond ((not found) (el-hash-match key table options default))
            ((el-hash-order-p layout) (values (cdr (aref (el-hash-order-slots layout) value)) t))
            ((el-weak-both-p options)
             (multiple-value-bind (v live) (gethash nil value)
               (unless live (remhash key table))
               (if live (values v t) (values default nil))))
            (t (values value t))))))

(defun el-puthash (key value table)
  (el-check-mutable-hash-table table)
  ;; A collectable key in a key-and-value table keeps just one weak
  ;; value slot alive. Neither endpoint keeps the other alive.
  (let* ((*el-hash-owner* table)
         (layout (el-hash-layout table))
         (options (and (consp layout) layout))
         (fixnums (el-weak-fixnums key options t))
         (k (unless fixnums (el-hash-match key table options))))
    (when fixnums (return-from el-puthash (setf (gethash key fixnums) value)))
    (cond ((el-hash-order-p layout) (el-ordered-put k value table layout))
          ((el-weak-both-p options)
           (let ((slot (or (gethash k table)
                           (setf (gethash k table)
                                 (miricl-js:make-weak-hash-table :test 'eq :weakness :value :size 1)))))
             (setf (gethash nil slot) value)))
          ((fourth options)
           (miricl-threads:without-interrupts
             ;; Like NIL, a fixnum value keeps its key alive even when boxed.
             (setf (gethash k (fourth options)) (unless (typep value 'fixnum) value)
                   (gethash k table) value)))
          (t (setf (gethash k table) value)))))

(defun el-hash-weakness (table)
  (unless (hash-table-p table) (el-wrong-type "hash-table-p" table))
  (case (cadr (el-weak-options table))
    (:key (el-intern "key")) (:value (el-intern "value"))
    (:key-and-value (el-intern "key-and-value"))
    (:key-or-value (el-intern "key-or-value"))))

(defun el-hash-description (table limit)
  ;; print-length counts key/value pairs, excluding metadata.
  (let ((test (el-hash-test table)) (weakness (el-hash-weakness table)) (count 0) data)
    (el-maphash (lambda (k v)
                  (when (or (not limit) (< count limit))
                    (push k data) (push v data))
                  (incf count))
                table)
    (values (append (list (el-intern "hash-table"))
                    (unless (eq test (el-intern "eql")) (list (el-intern "test") test))
                    (when weakness (list (el-intern "weakness") weakness)))
            (nreverse data) (and limit (< limit count)))))

(defun el-structure-literal (items position)
  (unless (and (consp items) (handler-case (el-list-length items) (elisp-error () nil)))
    (el-invalid-read position "Expected #s(type ...)"))
  (if (eq (car items) (el-intern "hash-table"))
      (let* ((props (cdr items))
             (test (el-option props "test" (el-intern "eql")))
             (weakness (el-option props "weakness"))
             (data (el-option props "data")))
        ;; Reading code in an editor must not invoke application callbacks.
        (unless (member test (mapcar #'el-intern '("eq" "eql" "equal")))
          (el-invalid-read position "Hash table literal requires a built-in test"))
        (unless (and (evenp (length props)) (evenp (el-list-length data)))
          (el-invalid-read position "Unpaired hash table property or key"))
        (let ((table (el-make-hash-table (el-intern ":test") test (el-intern ":weakness") weakness)))
          (loop for (key value) on data by #'cddr do (el-puthash key value table))
          table))
      (if (fboundp 'el-record) (apply #'el-record items)
          (el-invalid-read position "Record types unavailable"))))

(el-primitives
 ("make-hash-table" (&rest keyword-args) el-make-hash-table)
 ("hash-table-test" (table) el-hash-test)
 ("hash-table-weakness" (table) el-hash-weakness)
 ("hash-table-count" (table) el-hash-count)
 ("gethash" (key table &optional default) el-gethash)
 ("puthash" (key value table) el-puthash)
 ("sxhash-eq" (obj) el-identity-hash)
 ("sxhash-eql" (obj) el-identity-hash)
 ("sxhash-equal" (obj) el-equal-hash))
(def-el "sxhash-equal-including-properties" (obj)
  ;; Like GNU, only mix in text properties for a string at the top level.
  ;; Hash changes of properties, so splitting a run into equal parts
  ;; does not affect a lookup with an equivalent string.
  (let ((hash (el-equal-hash obj)))
    (when (el-string-p obj)
      (loop with end = (length (el-string-data obj)) and previous = 0
            for (start . plist) in (el-string-runs obj)
            for current = (el-text-property-hash plist)
            unless (= current previous)
              do (setq hash (logxor (ash hash -1) current end))
            do (setq end start previous current)))
    hash))

;; GNU keeps these two nominal values for compatibility, even for
;; tables constructed with explicit :rehash-size or :rehash-threshold.
(def-el "hash-table-rehash-size" (table)
  (unless (hash-table-p table) (el-wrong-type "hash-table-p" table))
  1.5d0)
(def-el "hash-table-rehash-threshold" (table)
  (unless (hash-table-p table) (el-wrong-type "hash-table-p" table))
  0.8125d0)

(def-el "hash-table-size" (table)
  (let ((fixnums (third (el-weak-options table))))
    (+ (hash-table-size table) (if fixnums (hash-table-size fixnums) 0))))
(def-el "hash-table-contains-p" (key table) (nth-value 1 (el-gethash key table)))
(defun el-remhash (key table)
  (el-check-mutable-hash-table table)
  (let* ((*el-hash-owner* table)
         (layout (el-hash-layout table))
         (options (and (consp layout) layout))
         (fixnums (el-weak-fixnums key options)))
    (if fixnums (remhash key fixnums)
        (let ((k (el-hash-match key table options)))
          (cond ((el-hash-order-p layout)
                 (miricl-threads:without-interrupts
                   (let ((i (gethash k table)))
                     (when (and i (remhash k table))
                       (setf (aref (el-hash-order-slots layout) i) (el-hash-order-free layout)
                             (el-hash-order-free layout) i)))))
                ((fourth options)
                 (miricl-threads:without-interrupts
                   (remhash k (fourth options))
                   (remhash k table)))
                (t (remhash k table))))))
  nil)
(def-el "remhash" (key table) (el-remhash key table))
(def-el "clrhash" (table)
  (el-check-mutable-hash-table table)
  (let ((layout (el-hash-layout table)))
    (miricl-threads:without-interrupts
      (cond ((el-hash-order-p layout)
             (el-register-hash-layout table (make-el-hash-order)))
            (layout
             (setf (third layout) nil)
             (when (fourth layout) (clrhash (fourth layout)))))
      (clrhash table))))
(def-el "maphash" (function table)
  (el-maphash (lambda (k v) (el-funcall function k v)) table) nil)
(def-el "copy-hash-table" (table)
  (let* ((copy (el-make-hash-table (el-intern ":test") (el-hash-test table)
                                   (el-intern ":weakness") (el-hash-weakness table)
                                   (el-intern ":size") (hash-table-size table)))
         (source (el-hash-layout table)))
    (if (el-hash-order-p source)
        ;; Copy the free chain too, so both tables reuse the same positions.
        (let* ((order (el-hash-layout copy)) (slots (el-hash-order-slots order)))
          (setf (el-hash-order-free order) (el-hash-order-free source))
          (loop for pair across (el-hash-order-slots source)
                do (if (consp pair)
                       (setf (gethash (car pair) copy)
                             (vector-push-extend (cons (car pair) (cdr pair)) slots))
                       (vector-push-extend pair slots))))
        (el-maphash (lambda (k v) (el-puthash k v copy)) table source))
    copy))

(el-defvar (el-intern "read-circle") t)
(el-defvar (el-intern "lread--unescaped-character-literals") nil)
(defun el-reader-source (text)
  ;; As for an archived utf-8-emacs library, retain one scalar per source
  ;; offset and keep exceptional characters separate from real U+FFFD.
  (setq text (el-check-string text))
  (if (stringp text) (values text *el-source-codes*)
      (let ((source (make-string (length text))) codes)
        (dotimes (i (length text))
          (let ((c (el-multibyte-code text i)))
            (when (el-nonscalar-p c)
              (unless codes (setq codes (make-hash-table :test 'eql)))
              (setf (gethash i codes) c c #xfffd))
            (setf (char source i) (code-char c))))
        (values source (when codes (cons source codes))))))

(defun el-read-from-string (string &optional start end origin)
  (multiple-value-bind (source *el-source-codes*) (el-reader-source string)
    (let ((*el-reading-obarray* (el-obarray nil)))
      (multiple-value-bind (form offset eof) (read-elisp source (or start 0) (or end (length source)) origin)
        (when eof (el-end-of-input offset))
        (cons form offset)))))

(defun el-read-string-stream (string &optional start end origin)
  ;; Only the public string reader turns incomplete input into a bare
  ;; end-of-file. The editor and terminal handle the raw condition separately.
  (handler-case (el-read-from-string string start end origin)
    (incomplete-input () (el-signal "end-of-file"))))

(el-primitives
 ("read-from-string" (string &optional start end) el-read-string-stream)
 ("lread--substitute-object-in-subtree" (object placeholder completed) el-substitute-object-in-subtree))
(el-defvar (el-intern "standard-input") t)
(defvar *el-read-stream* nil)

(defun el-read-function-stream (stream positioning)
  ;; Preserve the scanner's character indices, including for non-Unicode
  ;; Elisp codes. A non-character result is EOF, never an unread request.
  (let ((source (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (*el-reading-obarray* (el-obarray nil)) (*el-source-codes* nil) eof)
    (flet ((input (index &optional unread)
             (cond
               (unread
                (let ((code (el-source-code source index)))
                  (vector-pop source)
                  (when *el-source-codes* (remhash index (cdr *el-source-codes*)))
                  (el-funcall stream code)))
               ((< index (length source)) t)
               ((not eof)
                (let ((code (el-funcall stream)))
                  (cond ((not (el-character-p code)) (setq eof t) nil)
                        (t
                         (when (el-nonscalar-p code)
                           (unless *el-source-codes*
                             (setq *el-source-codes* (cons source (make-hash-table :test 'eql))))
                           (setf (gethash index (cdr *el-source-codes*)) code code #xfffd))
                         (vector-push-extend (code-char code) source)
                         t)))))))
      (handler-case
          (multiple-value-bind (object offset empty)
              (el-read-input source 0 #'input (when positioning 0))
            (declare (ignore offset))
            (when empty (el-signal "end-of-file" nil))
            object)
        (incomplete-input () (el-signal "end-of-file" nil))))))

(defun el-read (stream positioning)
  (let ((input (or stream (el-value (el-intern "standard-input")))))
    (cond ((el-string-p input) (car (el-read-string-stream input nil nil (when positioning 0))))
          ((or (and input (not (eq input t)) (el-symbol-p input)) (el-function-p input))
           (el-read-function-stream input positioning))
          (*el-read-stream* (funcall *el-read-stream* input positioning))
          (t (el-wrong-type "stringp" input)))))
(def-el "read" (&optional stream) (el-read stream nil))
(def-el "read-positioning-symbols" (&optional stream) (el-read stream t))
(defvar *el-unibyte-output* nil)
(defvar *el-print-keys*
  (mapcar #'el-intern
          '("quoted" "length" "level" "circle" "escape-newlines" "escape-control-characters"
            "escape-nonascii" "escape-multibyte" "charset-text-property" "unreadable-function"
            "gensym" "continuous-numbering" "number-table" "integers-as-characters" "symbols-bare")))
(defvar *el-print-variables*
  (mapcar (lambda (k) (el-intern (concatenate 'string "print-" (el-symbol-name k)))) *el-print-keys*))

(defun el-print-defaults ()
  ;; print.c:print_bind_all_defaults sets only print-quoted to t.
  (cons t (make-list (1- (length *el-print-variables*)))))

(loop for var in *el-print-variables* for init in (el-print-defaults) do
  (el-defvar var (if (eq var (el-intern "print-charset-text-property")) (el-intern "default") init)))

(defun el-print-with-overrides (object noescape overrides &optional stream)
  (let ((*el-print-to-unibyte* (and stream *el-unibyte-output* (funcall *el-unibyte-output* stream))))
    (unless overrides (return-from el-print-with-overrides (el-printed-string object noescape)))
    (let ((settings (if (eq overrides t) (list t) overrides))
          (values (mapcar #'el-cell *el-print-variables*)))
      (unless (consp settings) (el-wrong-type "consp" overrides))
      (el-list-length settings)
      (dolist (setting settings)
        (cond ((eq setting t) (setq values (el-print-defaults)))
              ((not (consp setting)) (el-wrong-type "consp" setting))
              (t (let ((index (position (car setting) *el-print-keys* :test #'el-eq)))
                   (unless index (el-wrong-type "symbolp" nil))
                   (setf (nth index values) (cdr setting))))))
      (progv *el-print-variables* (mapcar #'el-binding-value *el-print-variables* values)
        (el-printed-string object noescape)))))
(def-el "prin1-to-string" (object &optional noescape overrides)
  (el-print-with-overrides object noescape overrides))

(def-el "print--preprocess" (object)
  (when (el-cell (el-intern "print-circle"))
    (el-print-numbers object (el-cell (el-intern "print-gensym")) t))
  nil)

;;; Obarrays
(defstruct el-obarray-map table)
(el-defvar (el-intern "obarray") *el-standard-obarray*)
(el-defvar (el-intern "read-symbol-shorthands") nil)
(el-defvar (el-intern "lexical-binding") nil)
(el-defvar (el-intern "macroexp--dynvars") nil)
(el-defvar (el-intern "standard-output") t)
(unless *el-constants*
  (el-defvar (el-intern "most-positive-fixnum") most-positive-fixnum)
  (el-defvar (el-intern "most-negative-fixnum") most-negative-fixnum)
  (setf *el-constants* (mapcar #'el-intern '("most-positive-fixnum" "most-negative-fixnum"))))
(el-defvar (el-intern "emacs-major-version") 31)
(el-defvar (el-intern "emacs-minor-version") 1)
(el-defvar (el-intern "emacs-version") "31.1")
(el-defvar (el-intern "gensym-counter") 0)

(defun el-obarray-p (object)
  (or (eq object *el-standard-obarray*) (el-obarray-map-p object)))

(defun el-obarray (table)
  (let ((ob (or table (el-value (el-intern "obarray")))))
    (cond ((eq ob *el-standard-obarray*) (or *el-cleared-obarray* ob))
          ((el-obarray-map-p ob) (el-obarray-map-table ob))
          (t (el-wrong-type "obarrayp" ob)))))

(defun el-find-symbol (name table)
  (if (eq table *el-standard-obarray*)
      (cond ((equal name "t") (values t t)) ((equal name "nil") (values nil t))
            (t (find-symbol name table)))
      (gethash name table)))

(defun el-intern-in (name table)
  (cond ((eq table *el-standard-obarray*) (el-intern name))
        ((gethash name table))
        (t (setf (gethash name table) (make-symbol name)))))

(def-el "intern" (name &optional obarray)
  (unless (el-string-p name) (el-wrong-type "stringp" name))
  (el-intern-in (el-longhand (copy-seq (el-string name)) (el-cell (el-intern "read-symbol-shorthands")))
                (el-obarray obarray)))

(defun el-lookup-symbol (name table)
  (unless (or (el-symbol-p name) (el-string-p name)) (el-wrong-type "stringp" name))
  ;; A symbol argument denotes that exact object, even when its print
  ;; name would expand to another symbol in the current file.
  (if (el-string-p name)
      (values (el-find-symbol (el-longhand (el-string name) (el-cell (el-intern "read-symbol-shorthands"))) table))
      (let ((bare (el-remove-pos name)))
        (multiple-value-bind (result present) (el-find-symbol (el-symbol-name bare) table)
          (and present (eq bare result) name)))))

(def-el "intern-soft" (name &optional obarray)
  (el-lookup-symbol name (el-obarray obarray)))

(def-el "unintern" (name obarray)
  (let* ((table (el-obarray obarray))
         (symbol (el-remove-pos (el-lookup-symbol name table))))
    (when symbol
      (when (el-keyword-p symbol) (setf (get symbol 'el-former-keyword) t))
      (if (eq table *el-standard-obarray*)
          (unintern symbol table)
          (remhash (el-symbol-name symbol) table)))))

(def-el "obarrayp" (object) (el-obarray-p object))
(def-el "obarray-make" (&optional size)
  (unless (or (null size) (and (integerp size) (>= size 0))) (el-wrong-type "wholenump" size))
  (make-el-obarray-map :table (make-hash-table :test 'equal :size (or size 0))))
(def-el "obarray-clear" (obarray)
  (unless (el-obarray-p obarray) (el-wrong-type "obarrayp" obarray))
  (let ((empty (make-hash-table :test 'equal)))
    (if (eq obarray *el-standard-obarray*)
        (setq *el-cleared-obarray* empty)
        (setf (el-obarray-map-table obarray) empty)))
  nil)
(defun el-map-obarray (function obarray)
  (let ((table (el-obarray obarray)))
    (if (eq table *el-standard-obarray*)
        (progn (funcall function nil) (funcall function t)
               (do-symbols (s table) (funcall function s)))
        (maphash (lambda (k v) (declare (ignore k)) (funcall function v)) table)))
  nil)
(def-el "mapatoms" (function &optional obarray)
  (el-map-obarray (lambda (symbol) (el-funcall function symbol)) obarray))

;;; Sequences
(defun el-length (seq)
  (cond ((vectorp seq) (length (el-string-data seq))) ((listp seq) (el-list-length seq))
        ((el-char-table-p seq) #x400000)
        (t (el-wrong-type "sequencep" seq))))

(defun el-sequence (seq)
  (setq seq (el-string-data seq))
  (cond ((stringp seq) (map 'vector #'char-code seq))
        ((bit-vector-p seq) (map 'vector #'plusp seq))
        ((listp seq) (el-list-length seq) seq)
        ((vectorp seq) seq)
        (t (el-wrong-type "sequencep" seq))))

(defun el-array-check (array index)
  (unless (vectorp array) (el-wrong-type "arrayp" array))
  (unless (integerp index) (el-wrong-type "integerp" index))
  (let ((data (el-string-data array)))
    (unless (and (<= 0 index) (< index (length data)))
      (el-signal "args-out-of-range" (list array index)))
    data))

(defun el-closure-length (info)
  (cond ((getf info :interactive) 6) ((getf info :doc) 5) (t 3)))

(defun el-closure-ref (function index)
  (unless (integerp index) (el-wrong-type "integerp" index))
  (let ((info (el-lambda-info function)))
    (unless (and (<= 0 index) (< index (el-closure-length info)))
      (el-signal "args-out-of-range" (list function index)))
    ;; Source is retained for inspectable closures. Do not invent the
    ;; source or expose a compiler-private capture vector for other code.
    (case index
      (0 (if info (getf info :args)
             ;; Generic dispatchers can have a public signature without
             ;; a retained source body. Keep CL markers out of Elisp.
             (el-public-parameters (el-function-parameters function))))
      (1 (or (getf info :source-body) (el-error "Closure body unavailable")))
      (2 (let ((env (getf info :env *el-void*)))
           (cond ((eq env *el-void*) (el-error "Closure environment unavailable"))
                 ;; Closed library commands keep file-local special
                 ;; declarations. Give each command its own visible list.
                 ((and (null env) (getf info :lexical))
                  (setf (getf info :env) (append (getf info :specials) (list t))))
                 (t (el-reflect-environment env)))))
      (3 nil)
      (4 (getf info :doc))
      (5 (let ((form (getf info :interactive)))
           (if (cddr form) (vector (second form) (cddr form)) (second form)))))))

(defun el-aref (array index)
  ;; GNU aref and aset check the index before dispatch, even for non-arrays.
  (unless (typep index 'fixnum) (el-wrong-type "fixnump" index))
  (cond ((el-record-object-p array) (el-record-aref array index))
        ((el-closure-p array) (el-closure-ref array index))
        ((el-char-table-p array) (values (el-char-ref array index)))
        (t (setq array (el-array-check array index))
           (let ((x (aref array index)))
             (cond ((stringp array) (char-code x)) ((bit-vector-p array) (plusp x)) (t x))))))

(defun el-array-element (array value)
  (cond ((stringp array) (el-character value))
        ((el-wide-string-p array) (el-check-char-code value))
        ((bit-vector-p array) (if value 1 0))
        (t value)))

(defun el-aset (array index value)
  (unless (typep index 'fixnum) (el-wrong-type "fixnump" index))
  (cond ((el-record-object-p array) (el-record-aset array index value))
        ((el-char-table-p array) (el-char-set array index value))
        (t (setq array (el-array-check array index))
           (when (el-string-p array)
             (let ((code (el-check-char-code value)))
               (cond ((el-byte-string-p array)
                      (when (> code 255) (el-error "Attempt to store non-byte value into unibyte string")))
                     ((>= (el-string-code array index) 128)
                      (el-error "Attempt to replace non-ASCII char in multibyte string"))
                     ((and (>= code 128) (el-multibyte-string-p array))
                      (el-error "Attempt to store non-ASCII char into multibyte string"))
                     ((> code 255) (el-error "Attempt to store non-byte value into unibyte string")))))
           (setf (aref array index) (el-array-element array value))))
  value)

(def-el "propertize" (string &rest properties)
  (when (oddp (length properties))
    (el-signal "wrong-number-of-arguments"
               (list (el-intern "propertize") (1+ (length properties)))))
  (setq string (el-check-string string))
  (let ((result (copy-seq string)) (pairs (reverse properties)))
    (if (zerop (length string)) result
        (el-store-string-runs
         result
         (loop for (start . plist) in (or (el-string-runs string) '((0)))
               ;; text-properties-at exposes the plist, so check it before copying.
               do (unless (evenp (el-list-length plist)) (el-wrong-type "plistp" plist))
                  (setq plist (copy-list plist))
                  ;; Install pairs from right to left. The first occurrence wins.
                  (loop for (value key) on pairs by #'cddr
                        for entry = (el-plist-member plist key)
                        do (if entry (setf (cadr entry) value)
                               (setq plist (list* key value plist))))
               collect (cons start plist))))))

(defun el-copy-property-value (key value adjacent)
  ;; Adjacent compositions need distinct identities. Only the outer
  ;; cons is copied, as in composite.c's make_composition_value_copy.
  (if (and adjacent (consp value) (eq key (el-intern "composition")))
      (cons (car value) (cdr value)) value))

(defun el-copy-string-runs (entries start end &optional (offset 0) previous adjacent)
  ;; Substring and concat add the property pairs in order. Each new pair
  ;; goes at the front of the destination plist.
  (loop for (at . plist) in entries
        when (and (< at end) (or plist (> at start) (null previous) (cdar previous)))
          collect (let (copy)
                    (el-check-property-list plist)
                    (loop for (key value) on plist by #'cddr
                          do (setq copy (list* key (el-copy-property-value key value adjacent) copy)))
                    (cons (+ offset (max 0 (- at start))) copy)) into added
        until (<= at start)
        finally (return (nconc added previous))))

(defun el-subseq (seq &optional start end no-properties)
  (dolist (index (list start end))
    (when (and index (not (typep index 'fixnum))) (el-wrong-type "integerp" index)))
  (let* ((len (el-length seq))
         (a (if start (if (minusp start) (+ len start) start) 0))
         (b (if end (if (minusp end) (+ len end) end) len)))
    (unless (<= 0 a b len)
      (el-signal "args-out-of-range" (list seq start end)))
    (let ((copy (subseq (el-string-data seq) a b))
          (runs (and (not no-properties) (< a b) (el-string-p seq) (el-string-runs seq))))
      (if runs (el-store-string-runs copy (el-copy-string-runs runs a b)) copy))))

(defun el-append (sequences)
  (let ((tail nil))
    (loop for (seq . more) on sequences
          if more do (map nil (lambda (x) (push x tail)) (el-sequence seq))
          else return (nreconc tail seq))))

(defun el-concat-characters (sequences &optional string)
  ;; For concat, raw-byte character codes in a list or vector behave
  ;; like unibyte text. The string constructor keeps the codes as given.
  (when *el-cleared-strings* (setq sequences (mapcar #'el-string-data sequences)))
  (let (bytes wide non-ascii)
    (dolist (seq sequences)
      (cond ((stringp seq))
            ((el-byte-string-p seq) (setq bytes t))
            ((el-wide-string-p seq) (setq wide t))
            ((bit-vector-p seq) (el-wrong-type "sequencep" seq))
            (t (map nil (lambda (n)
                          (el-check-char-code n)
                          (cond ((and (not string) (>= n #x3fff80)) (setq bytes t))
                                ((el-nonscalar-p n) (setq wide t))
                                ((>= n 128) (setq non-ascii t))))
                    (el-sequence seq)))))
    (when (and bytes (or non-ascii
                         (some (lambda (seq)
                                 (and (stringp seq) (some (lambda (c) (> (char-code c) 127)) seq)))
                               sequences)))
      (setq wide t))
    (if (or wide bytes)
        (let ((result (make-array (reduce #'+ sequences :key #'el-length)
                                  :element-type (if wide '(unsigned-byte 32) '(unsigned-byte 8))))
              (i 0))
          (dolist (seq sequences result)
            (let ((promote (and wide (el-byte-string-p seq))))
              (map nil (lambda (n)
                         (setf (aref result i) (cond ((not wide) (logand n 255))
                                                     ((and promote (>= n 128)) (+ n #x3fff00))
                                                     (t n)))
                         (incf i))
                   (el-sequence seq)))))
        (with-output-to-string (out)
          (dolist (seq sequences)
            (if (stringp seq) (write-string seq out)
                (map nil (lambda (n) (write-char (el-character n) out)) (el-sequence seq))))))))

(defun el-concat-sequences (sequences)
  (let ((result (el-sampled-sequence "concat" (el-concat-characters sequences))))
    (if (and *el-string-properties* (some #'el-string-runs sequences))
        (let ((offset 0) runs previous)
          (dolist (seq sequences)
            (let ((size (el-length seq)) (entries (el-string-runs seq)))
              (when (plusp size)
                (cond (entries
                       (when (and (null runs) (plusp offset)) (push (list 0) runs))
                       (setq runs (el-copy-string-runs entries 0 size offset runs previous)))
                      ((cdar runs) (push (list offset) runs)))
                (setq previous entries)
                (incf offset size))))
          (el-store-string-runs result runs))
        result)))

(defun el-concat (&rest sequences) (el-concat-sequences sequences))

(defun el-map (type fn seq &rest more)
  (apply #'map type (lambda (&rest args) (apply #'el-funcall fn args))
         (el-sequence seq) (mapcar #'el-sequence more)))

(defun el-repeated-tail-p (tail span)
  ;; A callback may have broken the loop or redirected it to new cells.
  ;; Confirm that this very cursor still repeats within the observed span.
  ;; Stop silently at a dotted tail. The caller may find a match before it.
  (let ((cursor tail))
    (loop repeat span while (consp cursor)
          do (setq cursor (cdr cursor))
             (when (eq cursor tail) (return t)))))

(defmacro el-do-search-tails ((tail list &optional allow-dotted advance-first remaining) &body body)
  ;; Return a match immediately, even if a later tail is improper.
  ;; cl-some pops the current item before the callback, cl-every reads
  ;; its cdr afterwards. Recheck live links only at a repeated anchor.
  (let ((root (gensym)) (anchor (gensym)) (distance (gensym)) (power (gensym))
        (next (gensym)) (count (gensym)))
    `(let* ((,root ,list) (,tail ,root) (,anchor ,root) (,distance 0) (,power 1) (,count ,remaining))
       (loop while (consp ,tail)
             do (let ((,next (and ,advance-first (cdr ,tail))))
                  ,@body
                  (setq ,tail (if ,advance-first ,next (cdr ,tail))))
                ;; A finite slice can revisit a cell. Stop before checking the next link.
                (cond (,count (when (zerop (decf ,count)) (return ,tail)))
                      ((and (eq ,anchor ,tail) (el-repeated-tail-p ,tail (1+ ,distance)))
                       (el-signal "circular-list" (list ,root)))
                      ((= (incf ,distance) ,power)
                       (setq ,anchor ,tail ,distance 0 ,power (* 2 ,power))))
             finally (when (and ,tail (not ,allow-dotted)) (el-wrong-type "listp" ,tail))
                     (return ,tail)))))

(defun el-matching-tail (list predicate &optional allow-dotted advance-first remaining)
  (values nil
          (el-do-search-tails (tail list allow-dotted advance-first remaining)
            (when (funcall predicate (car tail)) (return-from el-matching-tail tail)))))

(defun el-search-list (key list test part &optional predicate)
  ;; Built-in comparisons need no per-item closure. Keep guest predicates
  ;; separate and resolve them on each call.
  (el-do-search-tails (tail list)
    (let ((item (car tail)))
      (when (or (not part) (consp item))
        (let ((value (case part (:car (car item)) (:cdr (cdr item)) (t item))))
          (when (cond ((eq test :predicate)
                       (if part (el-funcall predicate value key) (el-funcall predicate value)))
                      ((and (symbolp key) (symbolp value)) (eq key value))
                      ((eq test :eq) (el-eq key value))
                      ((eq test :eql) (el-eql key value))
                      ((eq key value) t)
                      ((numberp key) (eql key value))
                      ;; Compare strings directly while following clear-string redirects.
                      ((and (stringp key) (stringp value)) (el-string-equal key value))
                      (part (el-equal value key))
                      (t (el-equal key value)))
            ;; A successful predicate may have replaced (car tail).
            (return-from el-search-list (if part item tail)))))))
  nil)

(defun el-assoc (key list test inverse)
  (el-search-list key list (if test :predicate :equal) (if inverse :cdr :car) test))

;; Named objects owned by the process and editor layers supply their
;; ordering keys. Unregistered types compare as unordered with their peers.
(defvar *el-order-keys* (make-hash-table :test 'eq))

(defun el-order-kind (object)
  (cond ((realp object) :number)
        ((symbolp object) :symbol)
        ((consp object) :cons)
        ((el-string-p object) :string)
        ((bit-vector-p object) :bits)
        ((vectorp object) :vector)
        ((el-record-object-p object) :record)
        ((el-symbol-with-pos-p object) (if (el-positions-enabled-p) :symbol :positioned))
        (t (el-type-of object))))

(defun el-value-less (left right)
  ;; Compare elements until the first strict ordering. In particular,
  ;; distinct symbols with the same name, unordered types and 0 vs 0.0
  ;; are ties, so a later element may still decide the result.
  (let ((todo (list (cons left right))) seen)
    (loop while todo for task = (pop todo) do
      (if (vectorp task)
          ;; Complete a pair after its children, visiting vectors lazily
          ;; so a differing first element needs no work for the tail.
          (let ((state (aref task 0)) (a (aref task 1)) (b (aref task 2)) (i (aref task 3)))
            (cond ((and a (< i (length a)) (< i (length b)))
                   (incf (aref task 3))
                   (push task todo)
                   (push (cons (aref a i) (aref b i)) todo))
                  ((/= (length a) (length b)) (return (< (length a) (length b))))
                  (t (setf (cdr state) t))))
          (let ((a (car task)) (b (cdr task)))
            (unless (eql a b)
              (let ((kind (el-order-kind a)))
                (cond
                  ((and (null a) (consp b)) (return t))
                  ((and (consp a) (null b)) (return nil))
                  ((not (eq kind (el-order-kind b))) (el-signal "type-mismatch" (list a b)))
                  ((eq kind :number)
                   (cond ((< a b) (return t)) ((> a b) (return nil))))
                  ((eq kind :positioned)
                   (push (cons (el-symbol-with-pos-symbol a) (el-symbol-with-pos-symbol b)) todo))
                  ((or (eq kind :symbol) (eq kind :string))
                   (cond ((el-string-less a b) (return t)) ((el-string-less b a) (return nil))))
                  ((eq kind :bits)
                   (let ((i (mismatch a b)))
                     (when i
                       (return (or (= i (length a))
                                   (and (< i (length b)) (zerop (aref a i))))))))
                  ((member kind '(:cons :vector :record))
                   ;; Re-entering an unfinished pair means a cycle. A
                   ;; shared subtree already compared is just a tie.
                   (unless seen (setq seen (make-hash-table :test 'eq)))
                   (let ((state (assoc b (gethash a seen) :test #'eq)))
                     (cond ((not state)
                            (setq state (cons b nil))
                            (push state (gethash a seen))
                            (if (consp a)
                                (progn
                                  (push (vector state nil nil 0) todo)
                                  (push (cons (cdr a) (cdr b)) todo)
                                  (push (cons (car a) (car b)) todo))
                                (progn
                                  (when (eq kind :record)
                                    (setq a (el-record-components a) b (el-record-components b)))
                                  (push (vector state a b 0) todo))))
                           ((not (cdr state))
                            (if (consp a) (el-signal "circular-list" (list b))
                                (el-error "Circular structure in comparison"))))))
                  (t (let ((key (gethash (type-of a) *el-order-keys*)))
                       (when key
                         (push (cons (funcall key a) (funcall key b)) todo))))))))))))

(def-el "value<" (a b) (el-value-less a b))

(defun el-sort-vector (values less key reverse)
  ;; As in sort.c, evaluate each key once. Reversing both before and
  ;; after the stable sort keeps ties in their original relative order.
  ;; Both call sites have a fixed arity. Resolve each designator once,
  ;; selecting a direct entry only for the actual registered function.
  (let ((less (if less (el-binary-function less) #'el-value-less))
        (key (and key (el-unary-function key))))
    (when reverse (setq values (nreverse values)))
    (let ((sorted
            (if key
                (let* ((pairs (map 'vector (lambda (item) (cons (funcall key item) item)) values))
                       (ordered (stable-sort pairs less :key #'car)))
                  (map-into values #'cdr ordered))
                (stable-sort values less))))
      (if reverse (nreverse sorted) sorted))))

(def-el "sort" (sequence &rest keyword-args)
  "Sort a list or vector stably, returning a copy unless :in-place is non-nil."
  (let (key less reverse in-place)
    (cond ((and keyword-args (not (cdr keyword-args)))
           (setq less (car keyword-args) in-place t))
          ((oddp (length keyword-args)) (el-error "Invalid argument list"))
          (t (loop for (option value) on keyword-args by #'cddr do
               (cond ((eq option (el-intern ":key")) (setq key value))
                     ((eq option (el-intern ":lessp")) (setq less value))
                     ((eq option (el-intern ":reverse")) (setq reverse value))
                     ((eq option (el-intern ":in-place")) (setq in-place value))
                     (t (el-signal "error" (list "Invalid keyword argument" option)))))))
    (unless (or (listp sequence) (el-vector-p sequence))
      (el-wrong-type "list-or-vector-p" sequence))
    (let ((n (el-length sequence)))
      (if (< n 2)
          (if in-place sequence (copy-seq sequence))
          (let* ((input (cond ((listp sequence) (coerce sequence 'vector))
                              (in-place sequence)
                              (t (copy-seq sequence))))
                 (result (el-sort-vector input less key reverse)))
            (cond ((vectorp sequence) result)
                  (in-place
                   ;; A Lisp callback can have changed the list spine.
                   (unless (= n (el-list-length sequence))
                     (el-error "List changed during sorting"))
                   (replace sequence result))
                  (t (coerce result 'list))))))))

(defun el-public-length (sequence)
  (cond ((el-record-object-p sequence) (el-record-length sequence))
        ((el-closure-p sequence) (el-closure-length (el-lambda-info sequence)))
        (t (el-length sequence))))

(el-guarded-entries
 (el-register "length" '(sequence) #'el-public-length)
 ((seq) (vectorp seq) (length (el-string-data seq))))
(el-guarded-entries
 (el-register "aref" '(array index) #'el-aref)
 ((array index) (or (vectorp array) (el-char-table-p array)) (el-aref array index)))
(el-primitives
 ("aset" (array index value) el-aset)
 ("cl-subseq" (sequence start &optional end) el-subseq))
(el-register-list "append" 'sequences #'el-append)
(el-register-list "concat" 'sequences #'el-concat-sequences)

(def-el "substring" (string &optional start end)
  (unless (and (vectorp string) (not (bit-vector-p string))) (el-wrong-type "arrayp" string))
  (el-subseq string start end))
(def-el "substring-no-properties" (string &optional start end)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (el-subseq string start end t))

(def-el "length<" (sequence length) (< (el-length sequence) length))
(def-el "length>" (sequence length) (> (el-length sequence) length))
(def-el "length=" (sequence length) (= (el-length sequence) length))
(def-el "elt" (sequence index)
  (when (el-record-object-p sequence) (el-wrong-type "sequencep" sequence))
  (if (listp sequence) (car (el-nthcdr index sequence)) (el-aref sequence index)))
(def-el "fillarray" (array item)
  (cond ((el-char-table-p array)
         ;; A full keymap uses a char-table. Fill all character slots
         ;; and the default, retaining its parent and extra slots.
         (el-set-char-range array t item)
         (el-set-char-range array nil item)
         array)
        ((el-string-p array)
         (let ((data (el-string-data array))
               (code (el-check-char-code item)) (bytes (el-string-bytes array)))
           (cond ((and (= bytes (length data)) (not (el-wide-string-p data)))
                  (setq code (logand code 255)))
                 ((/= (* (length data) (el-char-bytes code)) bytes)
                  (el-error "Attempt to change byte length of a string")))
           (fill data (el-array-element data code))
           array))
        ((vectorp array) (fill array (el-array-element array item)))
        (t (el-wrong-type "arrayp" array))))
(defun el-vconcat (sequences)
  (let* ((parts (mapcar #'el-sequence sequences))
         (result (el-sampled-sequence "vconcat" (make-array (loop for part in parts sum (length part)))))
         (start 0))
    (dolist (part parts result)
      (replace result part :start1 start)
      (incf start (length part)))))
(el-register-list "vconcat" 'sequences #'el-vconcat)
(def-el "nconc" (&rest lists)
  ;; A dotted terminator is replaced by the next argument. Check each
  ;; spine after linking it, since an alias can introduce a cycle.
  (let (result tail)
    (loop for (part . more) on lists do
      (if tail (setf (cdr tail) part) (setq result part))
      (when (and part more)
        (unless (consp part) (el-wrong-type "consp" part))
        (setq tail part)
        (loop with slow = part for n from 1 while (consp (cdr tail)) do
          (setq tail (cdr tail))
          (when (evenp n)
            (setq slow (cdr slow))
            (when (eq slow tail) (el-signal "circular-list" (list part)))))))
    result))
(def-el "copy-sequence" (seq)
  (cond ((el-record-object-p seq) (el-record-copy seq))
        ((el-char-table-p seq) (el-copy-char-table seq))
        ((el-string-p seq)
         ;; A mutable copy of ASCII text must stay unibyte even after
         ;; aset stores a high byte. CL characters would turn it into Unicode.
         (setq seq (el-string-data seq))
         (let ((copy (if (and (stringp seq) (not (el-multibyte-string-p seq)))
                         (map '(vector (unsigned-byte 8)) #'char-code seq)
                         (copy-seq seq)))
               (runs (el-string-runs seq)))
           (if runs
               (el-store-string-runs
                copy (loop for (at . plist) in runs
                           do (el-check-property-list plist)
                           collect (cons at (copy-list plist))))
               copy)))
        (t (el-length seq) (copy-seq seq))))

(def-el "copy-alist" (alist)
  (el-list-length alist)
  (mapcar (lambda (item) (if (consp item) (cons (car item) (cdr item)) item)) alist))
(def-el "reverse" (seq) (el-length seq) (reverse (el-string-data seq)))
(def-el "nreverse" (seq)
  (el-length seq) (if (el-string-p seq) (reverse (el-string-data seq)) (nreverse seq)))
(def-el "member" (elt list) (el-search-list elt list :equal nil))
(def-el-direct "memq" (elt list) (el-search-list elt list :eq nil))
(def-el-direct "memql" (elt list) (el-search-list elt list :eql nil))
(def-el "member-if" (pred list) (el-search-list nil list :predicate nil pred))
(def-el "delq" (elt list) (el-list-length list) (delete elt list :test #'el-eq))
(defun el-remove-character (elt seq)
  (let* ((data (el-string-data seq))
         (copy (if (stringp data) (remove (el-character elt) data) (remove elt data))))
    (if (= (length copy) (length data)) seq copy)))
(def-el "delete" (elt seq) (el-length seq)
  (if (el-string-p seq) (el-remove-character elt seq) (delete elt seq :test #'el-equal)))
(def-el "remove" (elt seq) (el-length seq)
  (if (el-string-p seq) (el-remove-character elt seq) (remove elt seq :test #'el-equal)))
(def-el "assoc" (key alist &optional testfn) (el-assoc key alist testfn nil))
(def-el "assoc-string" (key alist &optional case-fold)
  (car (el-matching-tail
        alist
        (lambda (item)
          (let ((name (if (consp item) (car item) item)))
            (and (or (el-string-p name) (el-symbol-p name))
                 (el-string-equal key name case-fold))))
        t)))
(def-el-direct "assq" (key alist) (el-search-list key alist :eq :car))
(def-el "rassoc" (key alist) (el-search-list key alist :equal :cdr))
(def-el-direct "rassq" (key alist) (el-search-list key alist :eq :cdr))
(def-el "mapcar" (function sequence)
  "Apply FUNCTION to each element of SEQUENCE, collecting the results into a list."
  (el-map 'list function sequence))
(def-el "mapc" (function sequence) (el-map nil function sequence) sequence)
(def-el "mapcan" (function sequence)
  (let ((results (el-map 'list function sequence)))
    (dolist (list results) (el-list-length list))
    (apply #'nconc results)))
(def-el "mapconcat" (function sequence &optional separator)
  (let (parts)
    (map nil (lambda (x)
               (when (and parts separator) (push separator parts))
               (push (el-funcall function x) parts))
         (el-sequence sequence))
    (el-concat-sequences (nreverse parts))))

;;; Strings and output
(defun el-unibyte-string (bytes)
  (dolist (byte bytes)
    (unless (typep byte '(unsigned-byte 8)) (el-signal "args-out-of-range" (list byte))))
  (coerce bytes '(vector (unsigned-byte 8))))
(el-register-list "unibyte-string" 'bytes #'el-unibyte-string)
(defun el-multibyte-string-p (string)
  (setq string (el-string-data string))
  (or (el-wide-string-p string)
      (and (stringp string) (some (lambda (ch) (> (char-code ch) 127)) string))))
(el-primitives :direct ("multibyte-string-p" (string) el-multibyte-string-p))
(defun el-char-bytes (c)
  ;; Emacs stores eight-bit raw characters in two bytes.
  (cond ((< c 128) 1) ((or (< c 2048) (>= c #x3fff80)) 2)
        ((< c #x10000) 3) ((< c #x200000) 4) (t 5)))
(defun el-string-bytes (string)
  (setq string (el-string-data string))
  (cond ((el-byte-string-p string) (length string))
        ((stringp string) (loop for ch across string sum (el-char-bytes (char-code ch))))
        ((el-wide-string-p string) (loop for c across string sum (el-char-bytes c)))
        (t (el-wrong-type "stringp" string))))
(el-primitives ("string-bytes" (string) el-string-bytes))
(def-el "clear-string" (string)
  "Erase STRING and its text properties, leaving a unibyte string of nulls."
  (let* ((data (el-check-string string)) (bytes (el-string-bytes data)))
    (el-store-string-runs data nil)
    ;; Wipe the original contents even when the new byte vector
    ;; cannot reuse the old character storage. Empty strings keep
    ;; their representation, as in GNU Emacs.
    (when (plusp bytes)
      (fill data (el-array-element data 0))
      (unless (el-byte-string-p data)
        (unless *el-cleared-strings*
          (setq *el-cleared-strings*
                (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
        (setf (gethash string *el-cleared-strings*)
              (make-array bytes :element-type '(unsigned-byte 8) :initial-element 0)))))
  nil)
(el-register-list "string" 'characters
                  (lambda (characters) (el-concat-characters (list characters) t)))
(def-el "string-to-char" (string) (if (zerop (length string)) 0 (el-aref string 0)))
(defun el-repeated-character (length init)
  (if (el-nonscalar-p (el-check-char-code init))
      (make-array length :element-type '(unsigned-byte 32) :initial-element init)
      (make-string length :initial-element (code-char init))))
(defun el-character-string (character) (el-repeated-character 1 character))
(el-primitives ("char-to-string" (character) el-character-string))
(def-el "text-char-description" (character)
  (el-check-char-code character)
  (cond ((or (< character 32) (= character 127))
         (coerce (list #\^ (code-char (logxor character 64))) 'string))
        (t (el-character-string character))))
(def-el "make-string" (length init &optional multibyte)
  (unless (and (typep length 'fixnum) (>= length 0)) (el-wrong-type "wholenump" length))
  (let ((code (el-check-char-code init)))
    ;; ASCII may be either representation. Preserve the choice when
    ;; the caller later writes a byte with aset, including after a copy.
    (el-sampled-sequence "make-string"
      (cond ((and (< code 128) (not multibyte))
             (make-array length :element-type '(unsigned-byte 8) :initial-element code))
            ((or (< code 128) (zerop length))
             (make-array length :element-type '(unsigned-byte 32) :initial-element code))
            (t (el-repeated-character length code))))))
(def-el "string=" (s1 s2) (el-string-equal s1 s2))
(el-guarded-entries
 (el-register "string<" '(s1 s2) #'el-string-less)
 ((s1 s2) (and (stringp s1) (stringp s2)) (el-string-less s1 s2)))
(defun el-compare-ranges (str1 a b str2 x y ignore-case)
  (declare (inline el-multibyte-code) (type vector str1 str2)
           (type (integer 0 *) a b x y))
  (loop with cases = (and ignore-case (el-current-cases))
        for i from a for j from x for n from 1
        do (cond ((= i b) (return (if (= j y) t (- n))))
                 ((= j y) (return n))
                 (t (let ((c (el-multibyte-code str1 i))
                          (d (el-multibyte-code str2 j)))
                      (when (and cases (/= c d))
                        (setq c (el-simple-case c nil cases) d (el-simple-case d nil cases)))
                      (unless (= c d) (return (if (< c d) (- n) n))))))))

(def-el "compare-strings" (str1 start1 end1 str2 start2 end2 &optional ignore-case)
  ;; Compare indexed characters directly. Completion tables often pass
  ;; an end index beyond the shorter string to test a common prefix.
  (setq str1 (el-string-data str1) str2 (el-string-data str2))
  (flet ((bounds (text start end)
           (unless (el-string-p text) (el-wrong-type "stringp" text))
           (let* ((len (length text)) (a (or start 0)) (b (or end len)))
             (unless (integerp a) (el-wrong-type "integerp" a))
             (unless (integerp b) (el-wrong-type "integerp" b))
             (when (minusp a) (incf a len))
             (when (minusp b) (incf b len))
             (setq b (min b len))
             (unless (<= 0 a b) (el-signal "args-out-of-range" (list text start end)))
             (values a b))))
    (multiple-value-bind (a b) (bounds str1 start1 end1)
      (multiple-value-bind (x y) (bounds str2 start2 end2)
        (el-compare-ranges str1 a b str2 x y ignore-case)))))
(def-el "string>" (s1 s2) (el-string-less s2 s1))

(miricl:target-case
  (:wasi
   ;; Like Emacs without a collation library, use ordinary case-sensitive comparisons.
   (def-el "string-collate-lessp" (s1 s2 &optional locale ignore-case)
     (declare (ignore locale ignore-case)) (el-string-less s1 s2))
   (def-el "string-collate-equalp" (s1 s2 &optional locale ignore-case)
     (declare (ignore locale ignore-case)) (el-string-equal s1 s2)))
  (t
   (defun el-collate-c (a b rules fold)
     ;; wcscoll compares codepoints up to the first NUL. The C locale's
     ;; towlower folds ASCII while C.UTF-8 also folds other letters.
     (flet ((code (text i)
              (if (= i (length text)) 0
                  (let ((c (el-string-code text i)))
                    (cond ((not fold) c)
                          ((<= 65 c 90) (+ c 32))
                          ((and (eq rules :unicode) (<= 128 c #x10ffff) (not (<= #xd800 c #xdfff)))
                           (char-code (char-downcase (code-char c))))
                          (t c))))))
       (loop for i from 0 for x = (code a i) for y = (code b i)
             when (or (/= x y) (zerop x)) return (- x y))))

   (defun el-collate-language (a b locale fold)
     (handler-case
         (let* ((tag (js:to-js locale))
                (ctor (js:property (js:global "Intl") "Collator"))
                (methods (js:property (js:global "String") "prototype")))
           (when (zerop (js:from-js (js:property (js:invoke ctor "supportedLocalesOf" tag) "length")))
             (el-error "Invalid locale ~A" locale))
           (flet ((input (string)
                    (let* ((s (el-string string)) (nul (position (code-char 0) s))
                           (text (js:to-js (if nul (subseq s 0 nul) s))))
                      (if fold (js:call-with-this (js:property methods "toLocaleLowerCase") text tag)
                          text))))
             (js:from-js (js:call-with-this (js:property methods "localeCompare")
                                            (input a) (input b) tag))))
       (js:javascript-error () (el-error "Invalid locale ~A" locale))))

   (defun el-collate (s1 s2 locale fold)
     (let ((a (el-string-name s1)) (b (el-string-name s2)))
       (unless (or (null locale) (el-string-p locale)) (el-wrong-type "stringp" locale))
       (multiple-value-bind (tag rules)
           (el-locale-name "LC_COLLATE" (when locale (el-string locale)))
         (if tag (el-collate-language a b tag fold)
             (el-collate-c a b rules fold)))))

   (def-el "string-collate-lessp" (s1 s2 &optional locale ignore-case)
     (minusp (el-collate s1 s2 locale ignore-case)))
   (def-el "string-collate-equalp" (s1 s2 &optional locale ignore-case)
     (zerop (el-collate s1 s2 locale ignore-case)))))

;; The internal byte representation retains raw-byte escapes, including
;; on strings that also contain ordinary multibyte characters.
(defun el-internal-bytes (text)
  (if (el-multibyte-string-p text) (el-utf8-encode text :internal) (el-string-data text)))

(def-el "string-distance" (string1 string2 &optional bytecompare)
  (setq string1 (el-check-string string1) string2 (el-check-string string2))
  (let ((a (if bytecompare (el-internal-bytes string1) string1))
        (b (if bytecompare (el-internal-bytes string2) string2)))
    ;; Trim shared affixes before computing Levenshtein distance. Keep
    ;; just one row for the shorter part and the previous diagonal cell.
    (when (> (length a) (length b)) (rotatef a b))
    (let ((start 0) (n (length a)) (m (length b)))
      (loop while (and (< start n) (= (el-string-code a start) (el-string-code b start)))
            do (incf start))
      (loop while (and (< start n) (= (el-string-code a (1- n)) (el-string-code b (1- m))))
            do (decf n) (decf m))
      (decf n start)
      (decf m start)
      (if (zerop n) m
          (let ((row (make-array (1+ n))))
            (dotimes (j (1+ n)) (setf (aref row j) j))
            (loop for i from 1 to m
                  for code = (el-string-code b (+ start (1- i)))
                  for diagonal = (1- i) do
              (setf (aref row 0) i)
              (loop for j from 1 to n for old = (aref row j) do
                (setf (aref row j)
                      (if (= code (el-string-code a (+ start (1- j)))) diagonal
                          (1+ (min diagonal old (aref row (1- j)))))
                      diagonal old)))
            (aref row n))))))

;; fns.c uses gnulib's file version order on the internal bytes, even
;; for strings with embedded NUL or a mixture of raw bytes and text.
(defun el-version-group (s)
  (cond ((zerop (length s)) 0)
        ((/= (el-string-code s 0) 46) 4)
        ((= (length s) 1) 1)
        ((and (= (length s) 2) (= (el-string-code s 1) 46)) 2)
        (t 3)))

(defun el-version-letter-p (c) (or (<= 65 c 90) (<= 97 c 122)))

(defun el-version-prefix (s)
  ;; Ignore a trailing chain of extensions for the first comparison.
  ;; Each starts with a dot followed by an ASCII letter or tilde.
  (let ((start nil) (n (length s)))
    (loop for i from 1 below n for c = (el-string-code s i)
          do (cond ((and (= c 46) (< (1+ i) n)
                         (let ((next (el-string-code s (1+ i))))
                           (or (el-version-letter-p next) (= next 126))))
                    (unless start (setq start i)))
                   ((not (or (el-version-letter-p c) (= c 126) (<= 48 c 57)))
                    (setq start nil))))
    (or start n)))

(defun el-version-order (s i end)
  (if (= i end) -1
      (let ((c (el-string-code s i)))
        (cond ((= c 126) -2) ((<= 48 c 57) 0)
              ((el-version-letter-p c) c) (t (+ c 256))))))

(defun el-version-compare (a n b m)
  (let ((i 0) (j 0))
    (loop while (or (< i n) (< j m)) do
      (let ((x (el-version-order a i n)) (y (el-version-order b j m)))
        (cond ((and (<= -1 x 0) (<= -1 y 0))
               ;; Compare digit runs without constructing an integer.
               ;; Equal runs of different widths remain equal.
               (loop while (and (< i n) (= (el-string-code a i) 48)) do (incf i))
               (loop while (and (< j m) (= (el-string-code b j) 48)) do (incf j))
               (let ((difference 0))
                 (loop while (and (< i n) (< j m) (<= 48 (el-string-code a i) 57)
                                  (<= 48 (el-string-code b j) 57))
                       do (when (zerop difference)
                            (setq difference (- (el-string-code a i) (el-string-code b j))))
                          (incf i) (incf j))
                 (cond ((and (< i n) (<= 48 (el-string-code a i) 57)) (return 1))
                       ((and (< j m) (<= 48 (el-string-code b j) 57)) (return -1))
                       ((/= difference 0) (return difference)))))
              ((/= x y) (return (- x y)))
              (t (incf i) (incf j))))
      finally (return 0))))

(def-el "string-version-lessp" (string1 string2)
  (let* ((a (el-internal-bytes (el-string-name string1)))
         (b (el-internal-bytes (el-string-name string2)))
         (ga (el-version-group a)) (gb (el-version-group b)))
    (if (/= ga gb) (< ga gb)
        (let* ((n (el-version-prefix a)) (m (el-version-prefix b))
               (difference (el-version-compare a n b m)))
          (if (and (zerop difference) (or (< n (length a)) (< m (length b))))
              (minusp (el-version-compare a (length a) b (length b)))
              (minusp difference))))))

(el-defvar (el-intern "case-fold-search") t)
(defun el-search-code (code fold)
  (cond ((not fold) code)
        ((<= 65 code 90) (+ code 32))
        ((or (< code 128) (el-nonscalar-p code)) code)
        (t (char-code (char-downcase (code-char code))))))
(def-el "char-equal" (character1 character2)
  (let ((fold (el-value (el-intern "case-fold-search"))))
    (= (el-search-code (el-check-char-code character1) fold)
       (el-search-code (el-check-char-code character2) fold))))
(def-el "string-search" (needle haystack &optional start-pos)
  (setq needle (el-check-string needle) haystack (el-check-string haystack))
  (let ((start (or start-pos 0)))
    (unless (typep start 'fixnum) (el-wrong-type "fixnump" start))
    (unless (<= 0 start (length haystack)) (el-signal "args-out-of-range" (list start)))
    (if (or (and (stringp needle) (stringp haystack))
            (and (el-byte-string-p needle) (el-byte-string-p haystack))
            (and (el-wide-string-p needle) (el-wide-string-p haystack)))
        (search needle haystack :start2 start)
        ;; Different storage kinds use the multibyte character code, as
        ;; in compare-strings. Avoid converting the whole haystack.
        (search needle haystack :start2 start
                :test (lambda (a b) (= (el-multibyte-element needle a)
                                        (el-multibyte-element haystack b)))))))

(def-el "string-to-number" (string &optional base)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (let ((s (string-left-trim '(#\Space #\Tab) (el-string-punctuation string)))
        (radix (or base 10)))
    (unless (typep radix 'fixnum) (el-wrong-type "fixnump" radix))
    (unless (<= 2 radix 16) (el-signal "args-out-of-range" (list base)))
    (or (if (= radix 10) (el-decimal s t)
            (let* ((start (if (and (plusp (length s)) (find (char s 0) "+-")) 1 0))
                   (end (loop for i from start below (length s) for c = (char s i)
                              unless (and (< (char-code c) 128) (digit-char-p c radix)) return i
                              finally (return (length s)))))
              (when (> end start) (parse-integer s :radix radix :end end))))
        0)))

(defun el-format-decimal (op magnitude digits sharp)
  ;; For a binary rational N/2^k the exact decimal coefficient is N*5^k.
  ;; Round it once, ties to even, before choosing the notation for %g.
  ;; Extra precision only appends zeros, even for a subnormal.
  (let* ((exact (rational magnitude))
         (scale (1- (integer-length (denominator exact))))
         (coefficient (* (numerator exact) (expt 5 scale)))
         (text (format nil "~D" coefficient))
         (general (char= op #\g))
         (precision (case op (#\e (1+ digits)) (#\g (max 1 digits))))
         (drop (if precision (- (length text) precision) (- scale digits))))
    (when (plusp drop)
      (setq text (format nil "~D" (round coefficient (expt 10 drop))))
      (decf scale drop))
    (let* ((exponent (- (length text) scale 1))
           (scientific (or (char= op #\e)
                           (and general (or (< exponent -4) (>= exponent precision)))))
           (point (if scientific 1 (1+ exponent)))
           ;; END counts significant digits, including any padding.
           (end (cond ((null precision) (+ point digits))
                      ((and general (not sharp))
                       (max point (length (string-right-trim "0" text))))
                      ;; GNU printf keeps zero fractional places when
                      ;; rounding a whole field forces a switch to %e.
                      ((and general (= exponent precision) (> (length text) precision)) 1)
                      (t precision)))
           (dot (if (or sharp (> end point)) "." ""))
           (suffix (if scientific
                       (format nil "e~A~2,'0D" (if (minusp exponent) "-" "+") (abs exponent))
                       "")))
      (when (>= (+ (max 0 (- 1 point)) end (length dot) (length suffix)) array-total-size-limit)
        (el-error "String overflow"))
      (concatenate 'string (if (plusp point) (subseq text 0 point) "0") dot
                   (make-string (max 0 (- point)) :initial-element #\0)
                   (subseq text (max 0 point) (min end (length text)))
                   (make-string (max 0 (- end (length text))) :initial-element #\0)
                   suffix))))

(defun el-format-number (op value digits sign sharp zero-width)
  (unless (realp value) (el-error "Format specifier doesn't match argument type"))
  (when (and digits (>= digits array-total-size-limit)) (el-error "String overflow"))
  (let* ((integer (find op "diobBxX"))
         ;; Match GNU styled_format with a 64-bit long double significand.
         ;; Larger integers are converted to binary64.
         (x (if (or integer (typep value '(or (signed-byte 64) (unsigned-byte 64))))
                value (el-double value)))
         (nonfinite (or (el-nan-p x) (el-infinite-p x)))
         ;; Integer conversions discard the sign of a truncated zero.
         (number (if (and integer (not nonfinite)) (truncate x) x))
         (sign (if (minusp (if (floatp number) (float-sign number) number)) "-" (or sign "")))
         (n (unless nonfinite (abs number)))
         (text (cond (nonfinite
                      (when (find op "obBxX") (el-signal "overflow-error"))
                      (if (el-nan-p x) "nan" "inf"))
                     ;; At precision zero, integer zero has no digits except
                     ;; for %#o and the decimal conversion of a float.
                     ((and integer (eql digits 0) (zerop n)
                           (not (and sharp (char= op #\o)))
                           (not (and (floatp value) (find op "di")))) "")
                     (t (case op
                          ((#\d #\i) (format nil "~D" n))
                          (#\o (format nil "~O" n))
                          ((#\b #\B) (format nil "~B" n))
                          (#\x (string-downcase (format nil "~X" n)))
                          (#\X (format nil "~X" n))
                          ((#\f #\e #\g) (el-format-decimal op n (or digits 6) sharp))))))
         (prefix (if (and sharp (find op "bBxX") (not (zerop n)))
                     (concatenate 'string "0" (string op)) ""))
         (size (+ (length sign) (length prefix) (length text)))
         ;; Explicit integer precision disables width-based zero padding.
         ;; GNU styled_format counts a negative bignum's '-' in precision.
         (zeros (max (if (and sharp (char= op #\o) (not (zerop n))) 1 0)
                     (cond ((and integer digits)
                            (- digits (length text)
                               (if (and (integerp value) (< value most-negative-fixnum)) 1 0)))
                           (nonfinite 0)
                           (t (- zero-width size))))))
    (when (>= (+ size zeros) array-total-size-limit) (el-error "String overflow"))
    (if (= (+ size zeros) (length text)) text
        (concatenate 'string sign prefix (make-string zeros :initial-element #\0) text))))

(defun el-format-field (op value digits sign sharp zero-width)
  (case op
    (#\s (cond ((el-string-p value) (el-string-data value)) ((symbolp value) (el-symbol-spelling value))
               (t (el-printed-string value t))))
    (#\S (el-printed-string value))
    (#\c (el-character-string value))
    ((#\d #\i #\o #\b #\B #\x #\X #\f #\e #\g)
     (el-format-number op value digits sign sharp zero-width))
    (otherwise (el-error "Invalid format operation %~A" op))))

(defun el-quote-literal (text style)
  ;; Only the literal parts of a message use text-quoting-style. Keep
  ;; non-Unicode characters and unibyte text in their original strings.
  (let ((straight (eq style (el-intern "straight"))) (begin 0) parts)
    (unless (eq style (el-intern "grave"))
      (dotimes (i (length text))
        (let ((quote (case (el-string-code text i)
                       (96 (if straight "'" "‘"))
                       (39 (unless straight "’")))))
          (when quote
            (when (< begin i) (push (subseq text begin i) parts))
            (push quote parts)
            (setq begin (1+ i))))))
    (if parts
        (progn
          (when (< begin (length text)) (push (subseq text begin) parts))
          (el-concat-sequences (nreverse parts)))
        text)))

(defun el-format-run (runs at template &optional argument copy-composition)
  ;; Merge into a fresh plist. An explicit nil in the argument also
  ;; overrides the template, and neither input plist may be modified.
  (let (properties)
    (flet ((add (plist copy)
             (el-check-property-list plist)
             (loop for (key value) on plist by #'cddr
                   for entry = (el-plist-member properties key)
                   for new = (el-copy-property-value key value copy)
                   do (if entry (setf (cadr entry) new)
                          (setq properties (list* key new properties))))))
      (add template nil)
      (add argument copy-composition))
    (unless (el-same-properties-p properties (cdar runs))
      (when (and (null runs) (plusp at)) (push (list 0) runs))
      (push (cons at properties) runs))
    runs))

(defun el-format-string (source objects style)
  (setq source (el-check-string source))
  (let* ((string (el-string-punctuation source))
         (template (el-string-runs source)) (ranges (reverse template)) inherited runs
         (offset 0) (substitutions 0) (previous-end 0)
         (i 0) (end (length source)) (remaining objects) indexed (next 1) parts)
    ;; A bare %s needs no property merge. Preserve even repeated keys
    ;; in the argument's original intervals, as in styled_format.
    (when (and (null template) (string= string "%s") (el-string-p (car objects)))
      (return-from el-format-string (car objects)))
    (flet ((properties-at (at)
             (loop while (and ranges (<= (caar ranges) at))
                   do (setq inherited (cdr (pop ranges))))
             inherited)
           (digits ()
             (let ((start i))
               (loop while (and (< i end) (digit-char-p (char string i))) do (incf i))
               (and (< start i) (parse-integer string :start start :end i))))
           (argument ()
             (cond (indexed
                    (unless (< next (length indexed))
                      (el-error "Not enough arguments for format string"))
                    (prog1 (aref indexed next) (incf next)))
                   (remaining (pop remaining))
                   (t (el-error "Not enough arguments for format string")))))
      ;; Scan ASCII format directives, then concatenate the original
      ;; literals and fields without converting Emacs characters to CL.
      (loop while (< i end) for mark = (position #\% string :start i)
            do (unless (eql mark i)
                 (let ((text (subseq source i mark)) (stop (or mark end)))
                   (push (if style (el-quote-literal text style) text) parts)
                   ;; Requoting preserves character offsets even when the
                   ;; encoded length changes.
                   (when (or template (cdar runs))
                     (loop for at = i then (caar ranges)
                           do (setq runs (el-format-run runs (+ offset (- at i)) (properties-at at)))
                           while (and ranges (< (caar ranges) stop))))
                   (incf offset (- stop i))))
               (unless mark (return))
               (setq i (1+ mark))
               (let (left zero sharp sign (start i))
                 ;; A numbered field resets the cursor for following
                 ;; unnumbered fields. Only build the index on demand.
                 (let ((field (digits)))
                   (if (and field (< i end) (char= (char string i) #\$))
                       (progn
                         (unless indexed (setq indexed (coerce (cons source objects) 'vector)))
                         (setq next field)
                         (incf i))
                       (setq i start)))
                 (loop while (and (< i end) (find (char string i) "-0+# "))
                       do (case (char string i)
                            (#\- (setq left t))
                            (#\0 (setq zero t))
                            (#\+ (setq sign "+"))
                            (#\Space (unless sign (setq sign " ")))
                            (#\# (setq sharp t)))
                          (incf i))
                 (let* ((width (or (digits) 0))
                        (precision (when (and (< i end) (char= (char string i) #\.))
                                     (incf i) (or (digits) 0))))
                   (when (>= width array-total-size-limit) (el-error "String overflow"))
                   (when (= i end) (el-error "Format string ends in middle of format specifier"))
                   (let* ((op (char string i))
                          (percent (char= op #\%))
                          (text (if percent "%"
                                    (el-format-field op (argument) precision sign sharp
                                                     (if (and zero (not left)) width 0))))
                          (len (if (and precision (find op "sS"))
                                   (min (length text) precision) (length text)))
                          (padding (if percent 0 (max 0 (- width len))))
                          (stop (+ offset len padding))
                          (argument-runs (and (char= op #\s) (el-string-runs text))))
                     (when (and (< offset stop) (or template argument-runs (cdar runs)))
                       ;; The initial % supplies the field properties. For
                       ;; %% the second % is the literal that survives.
                       (let* ((base (properties-at (if percent i mark)))
                              ;; styled_format includes left padding in the
                              ;; argument range only for a styled template.
                              (start (if (or left template) offset (+ offset padding)))
                              ;; Count substitutions, not intervening literals
                              ;; or face changes within the same composition.
                              (copy (and (> substitutions 1) (plusp previous-end))))
                         (when (or (> start offset) (null argument-runs))
                           (setq runs (el-format-run runs offset base)))
                         (loop for (at . plist) in (reverse argument-runs)
                               while (< (+ start at) stop)
                               do (setq runs (el-format-run runs (+ start at) base plist copy)))))
                     (incf i)
                     (setq offset stop)
                     (unless percent (incf substitutions) (setq previous-end stop))
                     (when (and (plusp padding) (not left))
                       (push (make-string padding :initial-element #\Space) parts))
                     (push (if (< len (length text)) (subseq text 0 len) text) parts)
                     (when (and (plusp padding) left)
                       (push (make-string padding :initial-element #\Space) parts))))))
      (let ((result (el-concat-characters (nreverse parts))))
        (if runs (el-store-string-runs result runs) result)))))

;; Print functions pass a complete string to buffer and marker streams.
;; Only a function stream receives individual character codes.
(defvar *el-output-receiver* nil)
(defvar *el-stdout-newline* nil)

(defun el-output (text &optional stream ensure)
  (let ((target (or stream (el-value (el-intern "standard-output")) t)))
    (cond ((eq target t)
           ;; Batch Emacs tracks the last character actually sent to
           ;; stdout. A host stream can be fresh before any such output.
           (unless (and ensure *el-stdout-newline*)
             (write-string (el-display-string text))
             (when (plusp (length text))
               (setq *el-stdout-newline* (= (el-string-code text (1- (length text))) 10)))
             t))
          ((or (symbolp target) (el-function-p target))
           (when ensure (el-error "Unsupported function argument"))
           (dotimes (i (length text)) (el-funcall target (el-string-code text i)))
           t)
          (*el-output-receiver* (funcall *el-output-receiver* target text ensure))
          (t (el-signal "invalid-function" (list target))))))

(el-defvar (el-intern "text-quoting-style") nil)
(defun el-text-quoting-style ()
  ;; Both interactive hosts support Unicode quotation marks.
  (let ((style (el-value (el-intern "text-quoting-style"))))
    (if (or (eq style (el-intern "grave")) (eq style (el-intern "straight")))
        style (el-intern "curve"))))
(defun el-format (source &rest objects) (el-format-string source objects nil))
(defun el-format-message (source &rest objects)
  (el-format-string source objects (el-text-quoting-style)))
(el-primitives
 ("format" (string &rest objects) el-format)
 ("format-message" (string &rest objects) el-format-message)
 ("text-quoting-style" () el-text-quoting-style))
;; Like GNU Emacs's editfns.c, select the untranslated form by count.
(def-el "ngettext" (msgid msgid-plural n)
  (unless (el-string-p msgid) (el-wrong-type "stringp" msgid))
  (unless (el-string-p msgid-plural) (el-wrong-type "stringp" msgid-plural))
  (unless (integerp n) (el-wrong-type "integerp" n))
  (if (= n 1) msgid msgid-plural))
(def-el "message" (string &rest objects)
  (when string
    (let ((text (apply #'el-format-message string objects)))
      (write-line (el-display-string text))
      text)))
(defun el-print-output (object stream overrides lines)
  (let* ((target (or stream (el-value (el-intern "standard-output")) t))
         (text (el-print-with-overrides object nil overrides target)))
    (el-output (if lines (el-concat-characters (list (string #\Newline) text (string #\Newline))) text)
               target))
  object)
(def-el "prin1" (object &optional stream overrides) (el-print-output object stream overrides nil))
(def-el "princ" (object &optional stream) (el-output (el-printed-string object t) stream) object)
(def-el "print" (object &optional stream) (el-print-output object stream nil t))
(def-el "terpri" (&optional stream ensure)
  (el-output (string #\Newline) stream ensure))
(def-el "write-char" (character &optional stream)
  (el-output (string (el-character character)) stream) character)
(def-el "external-debugging-output" (character)
  "Write CHARACTER to standard error and return it."
  (unless (typep character 'fixnum) (el-wrong-type "fixnump" character))
  (let ((char (code-char (el-display-code (el-check-char-code character)))))
    ;; The VM's console is shared with stdout. Use Node's stderr for
    ;; that stream only, respecting a guest's redirected *error-output*.
    (or (miricl:target-case
          (:browser)
          (:wasi)
          (t (when (and (miricl:node-p) (eq (type-of *error-output*) 'stream))
               (js:invoke (js:property (js:global "process") "stderr") "write" (js:to-js (string char)))
               t)))
        (write-char char *error-output*)))
  character)
