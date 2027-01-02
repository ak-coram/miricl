;;; Generated functions embedded in library constants.  -*- lexical-binding: t; -*-

(defun mirimacs-test-dynamic-bindings (names values)
  (cl-progv names values (mapcar #'symbol-value names)))

;; Nested predicates in a detached library share their enclosing cells.
;; Exercise both the usual short circuit and writes after construction.
(let* ((unbound 'mirimacs-test-unbound-entry)
       (entry 'forward-char)
       (name "other")
       (test (lambda (item)
               (and (commandp item) (or (null case-fold-search) 'keep))))
       (filter (lambda (item)
                 (let ((hidden (get item 'mirimacs-test-hidden)))
                   (and (funcall test item)
                        (or (equal name (symbol-name item))
                            (not hidden) 'hide)))))
       (bound (lambda (item) (if (fboundp item) 'present)))
       (case-fold-search nil))
  (unless (and (eq (funcall test entry) t)
               (eq (funcall filter entry) t)
               (null (funcall filter unbound))
               (eq (funcall bound entry) 'present)
               (null (funcall bound unbound))
               (equal (func-arity filter) '(1 . 1))
               (condition-case nil (progn (funcall filter) nil)
                 (wrong-number-of-arguments t))
               (let ((case-fold-search t)) (eq (funcall test entry) 'keep)))
    (error "Wrong short-circuit result or arity"))
  (let* ((completion-ignore-case t)
         (completion-regexp-list '("FORWARD-CHAR\\|\\(\\<f\\).*\\(\\<c\\)" "ward-cha"))
         (names (all-completions "" obarray filter)))
    (unless (member (symbol-name entry) names)
      (error "Missing command matching the completion regexps"))
    ;; Alternatives can share no letters, and having all the letters
    ;; need not imply matching their order or their case.
    (setq completion-regexp-list '("X\\|FORWARD" "A"))
    (let ((matches (all-completions "" obarray filter)))
      (unless (and (member "forward-char" matches) (not (member "backward-char" matches)))
        (error "Wrong command matches for alternative patterns")))
    (setq completion-regexp-list '("df"))
    (when (member "forward-char" (all-completions "" obarray filter))
      (error "Command matched out-of-order letters"))
    (setq completion-ignore-case nil completion-regexp-list '("F"))
    (when (member "forward-char" (all-completions "" obarray filter))
      (error "Command matched with the wrong case"))
    ;; Reaching the bad regexp must signal even on a non-command.
    (setq completion-regexp-list (list (symbol-name unbound) "["))
    (unless (condition-case nil (progn (all-completions "" obarray filter) nil)
              (invalid-regexp t))
      (error "Predicate masked an invalid regexp")))
  ;; Reuse the predicate through changes to an alias target and to the
  ;; existing autoload declaration. Its library must stay unloaded.
  (let ((target (make-symbol "target"))
        (autoload-form (list 'autoload "mirimacs-test-missing" nil t nil)))
    (unwind-protect
        (progn
          (fset unbound target)
          (fset target autoload-form)
          (unless (funcall filter unbound) (error "Missing autoloaded command"))
          (setcar (nthcdr 3 autoload-form) nil)
          (when (funcall filter unbound) (error "Stale autoload declaration"))
          (fset target (cons 'macro (symbol-function entry)))
          (when (funcall filter unbound) (error "Macro mistaken for its expander"))
          (fset target entry)
          (unless (funcall filter unbound) (error "Lost replacement command")))
      (fmakunbound unbound)
      (fmakunbound target)))
  (let* ((delegate test)
         (outer (lambda (item) (and (funcall delegate item) 'accepted)))
         (replace (lambda () (setq delegate #'symbolp))))
    (when (funcall outer unbound) (error "Initial predicate skipped"))
    (funcall replace)
    (unless (eq (funcall outer unbound) 'accepted)
      (error "Sibling assignment to predicate ignored")))
  (let* ((delegate test)
         (outer (lambda (item) (and (funcall delegate item) 'accepted))))
    (setq delegate #'symbolp)
    (unless (eq (funcall outer unbound) 'accepted)
      (error "Later assignment to predicate ignored")))
  (let ((seen nil))
    (funcall (lambda (item) (setq seen 'before) (and (commandp item) t)) unbound)
    (unless (eq seen 'before) (error "Missing predicate prefix"))
    (funcall (lambda (item) (prog1 (and (commandp item) t) (setq seen 'after))) unbound)
    (unless (eq seen 'after) (error "Missing predicate suffix"))))

(defconst mirimacs-test-actions
  (list (lambda (item &optional width &rest extra)
          "Return the arguments."
          (list item width extra))))

(defun mirimacs-test-action-check ()
  (let* ((fn (car mirimacs-test-actions))
         (callback (lambda (head &rest tail) (cons fn (cons head tail))))
         (thunk (lambda () fn))
         (name (make-symbol "test-action"))
         (macro (cons 'macro fn))
         (arity (subr-arity fn)))
    (setcar arity 0)
    (unless (and (condition-case err (progn (subr-type name) nil)
                   (wrong-type-argument (equal (cdr err) (list 'subrp name))))
                 (not (fboundp name)))
      (error "Subroutine inspection affected an unbound name"))
    (fset name fn)
    (aset (subr-name fn) 0 ?*)
    (and (native-comp-function-p callback) (not (interpreted-function-p callback))
         (equal (subr-arity callback) '(1 . many))
         (equal (subr-type callback) '(function (t &rest t) t))
         (equal (help-function-arglist callback 'names) '(head &rest tail))
         (equal (funcall callback 1 2) (list fn 1 2))
         (native-comp-function-p thunk) (equal (subr-arity thunk) '(0 . 0))
         (equal (subr-type thunk) '(function () t))
         (eq (funcall thunk) fn)
         (equal (subr-name fn) "test-action") (equal (symbol-name name) "test-action")
         (compiled-function-p fn) (subrp fn) (native-comp-function-p fn)
         (not (or (primitive-function-p fn) (closurep fn)
                  (byte-code-function-p fn) (interpreted-function-p fn)
                  (native-comp-function-p name) (native-comp-function-p macro)))
         (eq (type-of fn) 'subr) (eq (cl-type-of fn) 'native-comp-function)
         (equal (subr-arity fn) '(1 . many))
         (equal (subr-type fn) '(function (t &optional t &rest t) t))
         (equal (func-arity name) (func-arity fn))
         (equal (func-arity macro) (subr-arity fn))
         (progn (setcdr macro (symbol-function 'identity))
                (equal (func-arity macro) '(1 . 1)))
         (equal (internal-subr-documentation fn) (documentation fn t))
         (equal (help-split-fundoc (documentation fn t) fn 'doc) "Return the arguments.")
         (equal (help-function-arglist fn 'names) '(item &optional width &rest extra))
         (equal (funcall name 1 2 3) '(1 2 (3)))
         (eq fn (mirimacs--compiled-closure #'error name))
         (eq fn (mirimacs--compiled-closure #'error fn)))))

(eval-when-compile
  (setq mirimacs-test-expansions 0)
  (defmacro mirimacs-test-expand ()
    (setq mirimacs-test-expansions (1+ mirimacs-test-expansions)))
  ;; The macro must be available below, but the unused result can
  ;; contain a function belonging to the detached compiler.
  (list (symbol-function 'car)))

(defconst mirimacs-test-functions
  (eval-when-compile
    (let* ((box (vector nil nil))
           (command
            (eval `(lambda (x)
                     (interactive (list 42))
                     (let ((read-x (lambda () x)))
                       (let ((x 7)) (cons (funcall read-x) ,box))))
                  t))
           (dynamic
            (eval '(lambda (x)
                     (let ((read-x (lambda () x)))
                       (let ((x 7)) (+ (mirimacs-test-expand) (funcall read-x)))))
                  nil)))
      ;; Only one function is called during compilation. The other
      ;; refers back to the same vector that will contain it.
      (funcall dynamic 1)
      (aset box 0 command)
      (aset box 1 dynamic)
      (setq mirimacs-test-saved command)
      box)))

(defconst mirimacs-test-again (eval-when-compile mirimacs-test-saved))

;; Equal characters can carry different properties. The first styled
;; string also occurs inside its own properties and again in the vector.
(defconst mirimacs-test-styled-strings
  ["note" #1=#("note" 0 4 (face bold owner #1#)) #("note" 0 4 (face italic)) #1#])

;; The detached compiler freezes each object on first use. Later
;; compile-time code can still change its own copy before the next form.
(defconst mirimacs-test-frozen
  (eval-when-compile (setq mirimacs-test-cell (list 41))))
(defconst mirimacs-test-shared
  (eval-when-compile
    (setcar mirimacs-test-cell 42)
    mirimacs-test-cell))
(unless (and (eq mirimacs-test-frozen mirimacs-test-shared)
             (equal mirimacs-test-frozen '(41)))
  (error "Shared library literal changed after its first use"))

;; Like GNU's prefilled dispatchers, quote a callback from a record
;; created before the detached compiler started.
(defconst mirimacs-test-dispatch
  (eval-when-compile
    (let ((fn (cl--generic-generalizer-specializers-function
               cl--generic-t-generalizer)))
      (vector fn (eval `(lambda (tag) (cons ',fn (funcall ',fn tag))) t)))))

;; Macros can see this file's declarations before initialization.
(defvar mirimacs-test-declared)
(eval-when-compile
  (unless (and (memq 'mirimacs-test-declared byte-compile-bound-variables)
               (not (boundp 'mirimacs-test-declared))
               (not (memq 'mirimacs-test-previous byte-compile-bound-variables)))
    (error "Wrong file declarations during macro expansion")))

;; The detached compiler starts with a macro autoload for this file.
;; Its temporary expander and properties must stay local to compilation.
(defmacro mirimacs-test-local (x)
  (declare (indent 1))
  (list '1+ x))
(defconst mirimacs-test-local-result
  (eval-when-compile
    (list (mirimacs-test-local 40)
          (get 'mirimacs-test-local 'lisp-indent-function))))
(function-put 'mirimacs-test-call 'compiler-macro
              (lambda (_form x)
                (if (assq 'mirimacs-test-local macroexpand-all-environment)
                    (macroexpand (list 'mirimacs-test-local x)
                                 macroexpand-all-environment)
                  :missing-environment)))
(defconst mirimacs-test-handler
  (eval-when-compile (get 'mirimacs-test-call 'compiler-macro)))
;; GNU's file compiler also compiles quoted definitions in defalias.
(defalias 'mirimacs-test-quoted '(macro lambda (x) (list '1+ x)))
(defalias 'mirimacs-test-cons (cons 'macro '(lambda (x) (list '1+ x))))
(defalias 'mirimacs-test-use-local
  '(lambda (x) (mirimacs-test-call (mirimacs-test-quoted (mirimacs-test-cons x)))))

;; GNU cl-typep quotes the predicate created by cl-deftype during
;; eval-and-compile. Keep the same literal for direct native checks.
(cl-deftype mirimacs-test-small () '(integer 0 60))
;; Same argument lists, distinct expanders and predicates.
(cl-deftype mirimacs-test-smaller () '(integer 0 23))
(defun mirimacs-test-small-p (value)
  (cl-typep value 'mirimacs-test-small))
(defconst mirimacs-test-small-predicate
  (eval-when-compile (get 'mirimacs-test-small 'cl-deftype-satisfies)))

;; As in semantic/db.el, EIEIO's list-of creates a predicate that
;; captures its element type during expansion of cl-typep.
(cl-deftype mirimacs-test-integers () '(list-of integer))
(cl-deftype mirimacs-test-strings () '(list-of string))
(defun mirimacs-test-list-types (value)
  (list (cl-typep value 'mirimacs-test-integers)
        (cl-typep value 'mirimacs-test-strings)))

;; Install the child method first.  The same argument can match a
;; different set of methods when the predicate's binding changes.
(defvar mirimacs-test-selection nil)
(defun mirimacs-test-selected-p (value)
  (and (eql value mirimacs-test-selection) (mirimacs-test-small-p value)))
(cl-deftype mirimacs-test-selected ()
  (declare (parents mirimacs-test-small))
  '(satisfies mirimacs-test-selected-p))
(cl-defmethod mirimacs-test-score ((value mirimacs-test-selected))
  (1+ (cl-call-next-method)))
(cl-defmethod mirimacs-test-score ((value mirimacs-test-small)) value)
(cl-defmethod mirimacs-test-score (_value) nil)
(cl-deftype mirimacs-test-range (limit) (list 'integer 0 limit))
(defun mirimacs-test-invalid-method ()
  (cl-defmethod mirimacs-test-score ((_value mirimacs-test-range)) nil))

(defconst mirimacs-test-positions
  (eval-when-compile
    (let* ((name (make-symbol "ephemeral"))
           (first (position-symbol name 37))
           (form (list 'lambda (list first) (list 'cons name (list 'quote first))))
           (lexical (eval form t))
           (dynamic (eval form nil)))
      ;; Leave one factory deferred and force the other before export.
      (let ((symbols-with-pos-enabled t)) (funcall dynamic 1))
      (vector name first first (position-symbol first first) (position-symbol 'car first)
              lexical dynamic))))
(defun mirimacs-test-position-call ()
  (let ((symbols-with-pos-enabled t))
    (list (eq (aref mirimacs-test-positions 1) (aref mirimacs-test-positions 3))
          (funcall (aref mirimacs-test-positions 4) '(42 43)))))

;; Build short-circuiting expressions of variable length in either dialect.
(defvar mirimacs-test-shadow :outer)
(defun mirimacs-test-step (item)
  (and (car item)
       (list item (boundp 'mirimacs-test-flag) mirimacs-test-shadow)))

(defun mirimacs-test-chain (items lexical)
  (eval (list 'lambda '(mirimacs-test-flag)
              (list 'let '(mirimacs-test-shadow)
                    (append '(and mirimacs-test-flag)
                            (mapcar (lambda (item)
                                      (list 'mirimacs-test-step (list 'quote item)))
                                    items))))
        lexical))

;; The callback is data until the GNU converter passes it to eval.
(defvar mirimacs-test-steps nil)
(defvar mirimacs-test-counter 0)
(defvar mirimacs-test-macros 0)
(defmacro mirimacs-test-syntax (operand &optional other)
  (setq mirimacs-test-macros (1+ mirimacs-test-macros))
  (list 'quote (list mirimacs-test-macros lexical-binding operand other)))
(defalias 'mirimacs-test-forward 'list)
(defalias 'mirimacs-test-parent 'mirimacs-test-forward)
(defun mirimacs-test-leaf (value)
  (setq mirimacs-test-steps (cons value mirimacs-test-steps))
  (fset 'mirimacs-test-forward 'cons)
  value)
(easy-menu-define mirimacs-test-menu nil "Native commands."
  '("Test"
    ("Nested"
     ["Step" (progn
               (setq mirimacs-test-counter (1+ mirimacs-test-counter))
               (mirimacs-test-parent
                (mirimacs-test-leaf mirimacs-test-counter)
                (if mirimacs-test-counter t (error "inactive branch"))))
      :active (mirimacs-test-syntax 42)])))
(easy-menu-define mirimacs-test-later nil "Filtered commands."
  '("Delayed" :filter identity
    ["Inspect" (progn (mirimacs-test-syntax (error "inactive macro operand")))]))
(defun mirimacs-test-consumer ()
  (easy-menu-make-symbol '(progn (setq mirimacs-test-counter 40
                                       mirimacs-test-counter (+ mirimacs-test-counter 2)))))
(defun mirimacs-test-built-menu (property tail)
  (easy-menu-create-menu
   "Built" (list property ["Data" (progn (error "only a property value"))]
                 (cons "Submenu" (cons ["Increment" (progn (1+ mirimacs-test-counter))] tail)))))
