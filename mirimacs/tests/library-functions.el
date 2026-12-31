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
;; GNU's file compiler also compiles quoted definitions in defalias.
(defalias 'mirimacs-test-quoted '(macro lambda (x) (list '1+ x)))
(defalias 'mirimacs-test-cons (cons 'macro '(lambda (x) (list '1+ x))))
(defalias 'mirimacs-test-use-local
  '(lambda (x) (mirimacs-test-call (mirimacs-test-quoted (mirimacs-test-cons x)))))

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
