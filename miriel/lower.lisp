;;;; Elisp expansion, binding and control flow. Every executable form reaches
;;;; the same HIR builder, including macros and calls back through eval.
(in-package #:miriel)

(defvar *el-evaluation-mode* :hir)
(defvar *el-lexical* nil)
(defvar *el-local-specials* nil)
(defvar *el-eval-bindings* nil)
(defvar *el-lowering-path* nil)
(defvar *el-definitions* (make-hash-table :test 'equal))
(defvar *el-catch-targets* nil)

(defun el-arity (form minimum &optional maximum)
  (let ((n (el-list-length (cdr form))))
    (unless (and (>= n minimum) (or (null maximum) (<= n maximum)))
      (el-signal "wrong-number-of-arguments" (list (car form) n)))
    n))

(defun el-guest-form-p (form name)
  (and (consp form) (eq (car form) (el-intern name))))

(defun el-quote (value) (list (el-intern "quote") value))

(defun el-backquote (value depth &optional path)
  ;; Preserve nested commas. A splice contributes a whole segment of a list,
  ;; while a dotted comma supplies the last argument to append.
  (let ((vectorp (and (vectorp value) (not (stringp value)))))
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

(defun el-expand-once (form environment)
  (when (and (consp form) (symbolp (car form)))
    (let* ((entry (assoc (car form) environment))
           (function (if entry (cdr entry) (el-macro (car form)))))
      (cond
        (function
         (el-list-length form)
         (return-from el-expand-once
           (values (apply #'el-funcall function (cdr form)) t)))
        ((and (not entry) (el-guest-form-p form "`"))
         (el-arity form 1 1)
         (return-from el-expand-once (values (el-backquote (second form) 1) t))))))
  (values form nil))

(defun el-check-macro-environment (environment)
  (el-list-length environment)
  (dolist (entry environment)
    (unless (and (consp entry) (symbolp (car entry)))
      (el-error "Expected a macro binding, got ~S" entry))))

(defun el-macroexpand-1 (form &optional environment)
  (el-check-macro-environment environment)
  (values (el-expand-once form environment)))

(defun el-macroexpand (form &optional environment)
  (el-check-macro-environment environment)
  (let ((seen nil))
    (loop
      (multiple-value-bind (next expanded) (el-expand-once form environment)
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
    (some (lambda (name) (or (eq name t) (el-condition-p symbol name))) names)))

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
               (el-funcall handler (el-error-descriptor condition)))))))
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

(defun el-hir-bind (name value environment)
  (let* ((special (or (not *el-lexical*) (member name *el-local-specials*) (el-special-p name)))
         (local (miricl-compiler::hir-bind-value
                 (el-writable-symbol name) value environment (when special (list name)))))
    ;; A local (defvar x) affects subsequent bindings but does not hide an
    ;; existing lexical variable.  symbol-value still sees the dynamic one.
    (if (and special
             (or (assoc name *el-eval-bindings*)
                 (let ((outer (assoc name environment)))
                   (and outer (not (miricl-compiler::hir-binding-special-p (cdr outer)))))))
        environment local)))

(defun el-write-eval-cell (cell value)
  (rplacd cell value)
  value)

(defun el-hir-variable (name environment &optional value)
  (let* ((binding (assoc name environment))
         (external (and (not binding) (cdr (assoc name *el-eval-bindings*)))))
    (cond
      (external
       (let ((cell (miricl-compiler::hir-read-variable external environment)))
         (if value (el-hir-call 'el-write-eval-cell cell value) (el-hir-call 'cdr cell))))
      ((and binding (not (miricl-compiler::hir-binding-special-p (cdr binding))))
       (if value (miricl-compiler::hir-write-variable name value environment)
           (miricl-compiler::hir-read-variable name environment)))
      (value (el-hir-call 'el-set (el-hir-constant name) value))
      (t (el-hir-call 'el-value (el-hir-constant name))))))

(defun el-body (forms environment)
  ;; A declaration with no initializer has lexical extent, even in a file
  ;; where the symbol has never been assigned a global value.
  (let ((*el-local-specials* *el-local-specials*) (result nil))
    (dolist (form forms)
      (setq result (el-lower form environment)))
    (or result (el-hir-constant nil))))

(defun el-lower-let (form environment sequential)
  (el-arity form 1)
  (let ((bindings (second form)))
    (el-list-length bindings)
    (el-hir-with-bindings
     (lambda ()
       (let ((local environment) (pending nil))
         (dolist (binding bindings)
           (when (consp binding) (el-arity binding 0 1))
           (let* ((name (el-writable-symbol (if (consp binding) (car binding) binding)))
                  (value (el-lower (and (consp binding) (second binding)) local)))
             (if sequential
                 (setq local (el-hir-bind name value local))
                 (push (cons name value) pending))))
         (dolist (pair (nreverse pending))
           (setq local (el-hir-bind (car pair) (cdr pair) local)))
         (el-body (cddr form) local))))))

(defun el-lower-cond (clauses environment)
  (if (null clauses)
      (el-hir-constant nil)
      (let ((clause (car clauses)))
        (el-list-length clause)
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

(defun el-lambda-parameters (parameters)
  (el-list-length parameters)
  (let ((state :required) (result nil))
    (dolist (parameter parameters)
      (cond
        ((eq parameter (el-intern "&optional"))
         (unless (eq state :required) (el-error "Misplaced &optional"))
         (setq state :optional)
         (push '&optional result))
        ((eq parameter (el-intern "&rest"))
         (unless (member state '(:required :optional)) (el-error "Misplaced &rest"))
         (setq state :rest)
         (push '&rest result))
        (t
         (when (eq state :done) (el-error "Unexpected argument after &rest parameter"))
         (when (eq state :rest) (setq state :done))
         (push (el-writable-symbol parameter) result))))
    (when (eq state :rest) (el-error "Missing &rest parameter"))
    (nreverse result)))

(defun el-lower-lambda (name arguments body environment)
  (let ((parameters (el-lambda-parameters arguments)))
    (when (and (stringp (car body)) (cdr body)) (pop body))
    (loop while (or (el-guest-form-p (car body) "declare")
                    (el-guest-form-p (car body) "interactive")) do (pop body))
    (el-hir-closure
     name parameters
     (lambda ()
       (let ((index 0) (rest nil) (local environment))
         (dolist (parameter parameters)
           (cond ((eq parameter '&rest) (setq rest t))
                 ((not (eq parameter '&optional))
                  (setq local (el-hir-bind parameter (el-hir-argument index rest) local))
                  (incf index))))
         (el-body body local))) t)))

(defun el-lower-condition-case (form environment)
  (el-arity form 2)
  (let ((var (and (second form) (el-writable-symbol (second form))))
        (body (el-hir-closure nil nil (lambda () (el-lower (third form) environment))))
        (success nil) (handlers nil))
    (dolist (clause (cdddr form))
      (unless (and (consp clause) (el-list-length clause))
        (el-error "Malformed condition-case clause"))
      (let* ((condition (car clause))
             (handler
               (el-hir-closure nil (list (or var (gensym)))
                 (lambda ()
                   (el-body (cdr clause) (if var (el-hir-bind var (el-hir-argument 0) environment)
                                            environment))))))
        (if (eq condition (el-intern ":success"))
            (setq success handler)
            (let ((names (if (symbolp condition) (list condition) condition)))
              (el-list-length names)
              (unless (every #'symbolp names) (el-error "Expected condition names"))
              (push (el-hir-constant names) handlers)
              (push handler handlers)))))
    (apply #'el-hir-call 'el-handle body (or success (el-hir-constant nil)) (nreverse handlers))))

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
  (let* ((symbol (el-writable-symbol (second form)))
         (args (third form)) (body (cdddr form))
         (doc (when (and (stringp (car body)) (cdr body)) (car body)))
         (name (el-hir-constant symbol))
         (fn (el-lower-lambda symbol args body environment)))
    (el-hir-call (if (eq kind :defmacro) 'el-defmacro 'el-fset)
                 name fn (el-hir-constant doc) (el-hir-constant args))
    (el-hir-call 'el-record-definition name (el-hir-constant (el-definition-info symbol kind args doc)))))

(defun el-lower-defvar (form environment kind)
  (el-arity form (if (eq kind :defvar) 1 2) 3)
  (let* ((symbol (el-writable-symbol (second form)))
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
    (dolist (op '(:quote :function :lambda :if :cond :and :or :progn :prog1 :prog2 :while
                  :let :let* :setq :defvar :defconst :defun :defmacro :defsubst
                  :catch :unwind-protect :condition-case :condition-case-unless-debug
                  :declare :interactive :eval-and-compile :eval-when-compile))
      (setf (gethash (el-intern (string-downcase (symbol-name op))) table) op))
    table))

(defun el-lower-call (form environment)
  ;; Resolve the operator before evaluating arguments. An argument can
  ;; redefine it, but only a later call will observe that change.
  (let* ((operator (car form))
         (function
           (cond ((symbolp operator) (el-hir-call 'el-function (el-hir-constant operator)))
                 ((el-guest-form-p operator "lambda") (el-lower operator environment))
                 (t (el-signal "invalid-function" (list operator))))))
    (el-hir-invoke function (loop for arg in (cdr form) collect (el-lower arg environment)))))

(defun el-lower-expanded (form environment)
  (cond
    ((or (null form) (eq form t) (el-keyword-p form)) (el-hir-constant form))
    ((symbolp form) (el-hir-variable (el-check-symbol form) environment))
    ((atom form) (el-hir-constant form))
    (t
     (el-list-length form)
     (let ((op (gethash (car form) *el-operators*)) (args (cdr form)))
       (case op
         (:quote (el-arity form 1 1) (el-hir-constant (first args)))
         (:function
          (el-arity form 1 1)
          (if (el-guest-form-p (first args) "lambda")
              (el-lower (first args) environment)
              (el-hir-constant (first args))))
         (:lambda
          (el-arity form 1)
          (el-lower-lambda nil (first args) (rest args) environment))
         ((:declare :interactive) (el-hir-constant nil))
         ((:progn :eval-when-compile :eval-and-compile) (el-body args environment))
         ((:prog1 :prog2)
          (el-arity form (if (eq op :prog1) 1 2))
          (when (eq op :prog2) (el-lower (pop args) environment))
          (prog1 (el-lower (pop args) environment)
            (when args (el-body args environment))))
         (:if
          (el-arity form 2)
          (el-hir-branch (el-lower (first args) environment)
                         (lambda () (el-lower (second args) environment))
                         (lambda () (el-body (cddr args) environment))))
         (:cond (el-lower-cond args environment))
         ((:and :or) (el-lower-boolean args environment (eq op :and)))
         (:while
          (el-arity form 1)
          (el-hir-while (lambda () (el-lower (first args) environment))
                        (lambda () (el-body (rest args) environment))))
         ((:let :let*) (el-lower-let form environment (eq op :let*)))
         (:setq
          (let ((value nil))
            (loop while args do
              (let ((name (el-check-symbol (pop args))))
                (unless args
                  (el-signal "wrong-number-of-arguments" (list (car form) (length (cdr form)))))
                (setq value (el-hir-variable name environment (el-lower (pop args) environment)))))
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
          (miricl-compiler::hir-single
           (miricl-compiler::hir-emit
            :control-call
            (list miricl-compiler::*hir-dynamic*
                  (el-hir-closure nil nil (lambda () (el-lower (first args) environment)))
                  (el-hir-constant nil)
                  (el-hir-closure nil nil (lambda () (el-body (rest args) environment))))
            :multiple '(3) :call)))
         ((:condition-case :condition-case-unless-debug) (el-lower-condition-case form environment))
         (otherwise (el-lower-call form environment)))))))

(defun el-form-range (form)
  (or (and *el-source-ranges* (gethash form *el-source-ranges*)) *el-current-range*))

(defun el-lower (form environment)
  (if (atom form)
      (el-lower-expanded form environment)
      (let* ((expanded (el-macroexpand form))
             (*el-current-range* (el-form-range form)))
        (when (member form *el-lowering-path* :test #'eq)
          (el-signal "circular-list" (list form)))
        (let ((*el-lowering-path* (cons form *el-lowering-path*)))
          (el-hir-at-source form environment (lambda () (el-lower-expanded expanded environment)))))))

(defun el-compile-form (expanded debug)
  (el-hir-payload
   (mapcar #'cdr *el-eval-bindings*)
   (lambda ()
     ;; Pass eval's lexical pairs at invocation, never as embedded literals.
     ;; A closure keeps the pair, so SETQ also updates the caller's alist.
     (let ((environment nil))
       (loop for (nil . key) in *el-eval-bindings* for index from 0 do
         (setq environment (miricl-compiler::hir-bind-value key (el-hir-argument index) environment nil)))
       (el-hir-at-source expanded environment
                         (lambda () (el-lower-expanded expanded environment)))))
   debug))

(defun el-run-form (form cells debug)
  (let* ((*el-current-range* (el-form-range form))
         (expanded (el-macroexpand form)))
    (if (and (consp expanded) (member (gethash (car expanded) *el-operators*)
                                      '(:progn :eval-and-compile :eval-when-compile)))
        ;; Top-level definitions take effect before expanding their siblings.
        (progn
          (el-list-length expanded)
          (when (member expanded *el-lowering-path*) (el-signal "circular-list" (list expanded)))
          (let ((*el-lowering-path* (cons expanded *el-lowering-path*)) (value nil))
            (dolist (child (cdr expanded) value) (setq value (el-run-form child cells debug)))))
        (let* ((wire (el-compile-form expanded debug))
               (miricl-compiler::*hir-transient-locations* t)
               (entry (ecase *el-evaluation-mode*
                        (:hir (miricl-compiler:load-hir-code wire))
                        (:native (miricl-compiler::compile-native-hir wire :name 'submission)))))
          (values (apply entry cells))))))

(defun eval-form (form &optional lexical)
  "Evaluate a guest datum. LEXICAL is nil, t or an alist of variable bindings."
  (let ((*el-lexical* (not (null lexical)))
        (*el-local-specials* nil) (*el-eval-bindings* nil)
        (*el-lowering-path* nil) (*el-current-range* nil)
        (*el-source-ranges* nil) (*el-source-file* nil) (cells nil))
    (when (and lexical (not (eq lexical t)))
      (el-list-length lexical)
      (dolist (entry lexical)
        (if (symbolp entry)
            (push (el-check-symbol entry) *el-local-specials*)
            (progn
              (unless (consp entry) (el-wrong-type "consp" entry))
              (push (cons (el-writable-symbol (car entry)) (gensym)) *el-eval-bindings*)
              (push entry cells)))))
    (setq *el-eval-bindings* (nreverse *el-eval-bindings*))
    (el-run-form form (nreverse cells) nil)))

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
        (*el-source-file* file) (*el-source-revision* revision)
        (*el-source-base* start) (*el-source-line* line) (*el-source-column* column)
        (*el-source-ranges* (make-hash-table :test 'eq))
        (*el-source-lines* (el-source-line-starts source))
        (*el-current-range* nil) (*el-lowering-path* nil)
        (*el-local-specials* nil) (*el-eval-bindings* nil)
        (position 0) (value nil))
    (progv (list (el-intern "lexical-binding")) (list lexical)
      (loop
        (multiple-value-bind (form end eof) (read-elisp source position)
          (when eof (return value))
          (setq position end)
          (when (or (not include) (funcall include form))
            (setq value (el-run-form form nil debug))))))))
