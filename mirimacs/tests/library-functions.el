;;; Generated functions embedded in library constants.  -*- lexical-binding: t; -*-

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

;; Like GNU's prefilled dispatchers, quote a callback from a record
;; created before the detached compiler started.
(defconst mirimacs-test-dispatch
  (eval-when-compile
    (let ((fn (cl--generic-generalizer-specializers-function
               cl--generic-t-generalizer)))
      (vector fn (eval `(lambda (tag) (cons ',fn (funcall ',fn tag))) t)))))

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
(defun mirimacs-test-small-p (value)
  (cl-typep value 'mirimacs-test-small))
(defconst mirimacs-test-small-predicate
  (eval-when-compile (get 'mirimacs-test-small 'cl-deftype-satisfies)))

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
