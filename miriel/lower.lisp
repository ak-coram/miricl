;;;; Elisp expansion, binding and control flow. Every executable form reaches
;;;; the same HIR builder, including macros and calls back through eval.
(in-package #:miriel)

(defvar *el-evaluation-mode* :hir)
(defvar *el-lexical* nil)
(defvar *el-local-specials* nil)
(def-el "internal-make-var-non-special" (symbol)
  ;; startup.el uses this for argument-processing variables like argv.
  (remhash (el-check-symbol symbol) *el-specials*)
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
(defvar *el-compiling-library* nil)
(defvar *el-library-initializer* nil)
(defvar *el-file-expander* nil)
(defvar *el-file-factories* nil)
(defvar *el-frames* nil)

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
  (when (and (consp form) (or (symbolp (car form)) (el-special-form-p (car form))))
    (let* ((entry (assoc (car form) environment))
           (function (if entry (cdr entry) (el-macro (car form) lowering))))
      (cond
        (function
         (el-list-length form)
         ;; GNU eval-and-compile passes macroexp--dynvars to eval. Give
         ;; lowering's macros the in-scope declarations, without exposing
         ;; compiler lists to mutation. Explicit Lisp macroexpand calls
         ;; already have the caller's own binding (e.g. macroexp.el).
         (return-from el-expand-once
           (values
            (if lowering
                (let ((vars (el-intern "macroexp--dynvars")))
                  (progv (list vars) (list (el-binding-value vars (copy-list *el-local-specials*)))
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
    (unless (and (consp entry) (symbolp (car entry)))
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

(defun el-hir-bind (name value environment &optional open)
  (let* ((special (or (not *el-lexical*) (member name *el-local-specials*) (el-special-p name)))
         (target (if special (el-variable-target name) name))
         (local (miricl-compiler::hir-bind-value
                 (el-writable-symbol target)
                 (cond (special (el-hir-call 'el-binding-value (el-hir-constant target) value))
                       (open (el-hir-call 'cons (el-hir-constant name) value))
                       (t value))
                 environment (when special (list target)))))
    (when (and open (not special)) (push (car local) *el-open-bindings*))
    ;; A local (defvar x) affects subsequent bindings but does not hide an
    ;; existing lexical variable.  symbol-value still sees the dynamic one.
    (if (and special
             (or (assoc name *el-eval-bindings*)
                 (let ((outer (assoc name environment)))
                   (and outer (not (miricl-compiler::hir-binding-special-p (cdr outer)))))))
        environment local)))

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
    ;; A non-list has no bindings to lower. Signal only if execution
    ;; reaches this form, with its surrounding condition handlers active.
    (unless (listp bindings)
      (return-from el-lower-let
        (el-hir-call 'el-wrong-type (el-hir-constant "listp") (el-hir-constant bindings))))
    (el-list-length bindings)
    (el-hir-with-bindings
     (lambda ()
       ;; The upstream oclosure--lambda macro marks the slot LET with
       ;; oclosure--fix-type. Only these bindings need Lisp-visible pairs.
       (let* ((open (and *el-lexical* (not sequential)
                         (el-guest-form-p (third form) "oclosure--fix-type")))
              (*el-open-bindings* *el-open-bindings*)
              (local environment) (pending nil))
         (dolist (binding (copy-list bindings))
           (when (consp binding) (el-arity binding 0 1))
           (let* ((name (el-writable-symbol (if (consp binding) (car binding) binding)))
                  (value (el-lower (and (consp binding) (second binding)) local)))
             (if sequential
                 (setq local (el-hir-bind name value local))
                 (push (cons name value) pending))))
         (dolist (pair (nreverse pending))
           (setq local (el-hir-bind (car pair) (cdr pair) local open)))
         (el-body (cddr form) local))))))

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

(defun el-lambda-parameters (parameters &optional invalid)
  ;; Only closure construction can defer a bad signature until invocation.
  ;; Generic functions and methods need a usable parameter list immediately.
  (el-list-length parameters)
  (let ((state :required) (result nil))
    (dolist (parameter parameters)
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
  ;; Emacs binds repeated names from left to right. Preserve every guest
  ;; binding below, but give duplicate argument slots distinct HIR names.
  (el-hir-closure
   name (loop for tail on parameters for arg = (car tail)
              collect (if (member arg (cdr tail)) (make-symbol (symbol-name arg)) arg))
   (lambda ()
     (let ((index 0) (rest nil) (local environment))
       (dolist (parameter parameters)
         (cond ((eq parameter '&rest) (setq rest t))
               ((not (eq parameter '&optional))
                (setq local (el-hir-bind parameter (el-hir-argument index rest) local))
                (incf index))))
       (el-body (copy-list body) local))) t))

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

(defun el-lambda-info (function)
  (when (el-guest-form-p function "macro") (setq function (cdr function)))
  (miricl:target-case
    (:wasi (when (typep function 'el-hir-lambda) (slot-value function 'info)))
    (t (when *el-lambda-metadata* (gethash function *el-lambda-metadata*)))))

(defvar *el-native-parameters* nil)
(defvar *el-generics*)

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
    (when gf (return-from el-function-parameters (miricl-mop:generic-function-lambda-list gf))))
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
    (el-funcall function (first frame) (second frame) (copy-list (cddr frame)) nil)))

(def-el "backtrace-frame--internal" (function number base)
  (unless (and (typep number 'fixnum) (>= number 0)) (el-wrong-type "wholenump" number))
  (let* ((frame (list t (el-intern "backtrace-frame--internal") function number base))
         (*el-frames* (cons frame *el-frames*)))
    (el-apply-frame function (car (el-nthcdr number (el-backtrace-from base))))))

(defun el-mapbacktrace (function &rest bases)
  ;; Leave out an omitted BASE in the argument list of the current frame.
  (let* ((frame (list* t (el-intern "mapbacktrace") function bases))
         (*el-frames* (cons frame *el-frames*)))
    (dolist (entry (el-backtrace-from (car bases)))
      (el-apply-frame function entry))))
(el-primitives ("mapbacktrace" (function &optional base) el-mapbacktrace))

(defun el-install-lambda (info)
  ;; A named Lisp frame is visible even after compilation, including through
  ;; an existing reference after the definition has been replaced. The
  ;; native body remains a direct call, with no compiler on the hot path.
  (let ((function
           (lambda (&rest args)
             (let ((*el-frames* (cons (list* t (getf info :name) args) *el-frames*)))
               (apply (or (getf info :entry) (el-force-definition info)) args)))))
    (miricl:target-case
      (:wasi
       (let ((object (make-instance 'el-hir-lambda :info info)))
         (miricl-mop:set-funcallable-instance-function object function)
         object))
      (t
       (unless *el-lambda-metadata*
         (setq *el-lambda-metadata* (miricl-js:make-weak-hash-table :test 'eq :weakness :key)))
       (setf (gethash function *el-lambda-metadata*) info)
       function))))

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
  ;; OClosure copies replace the slot pairs and share the remaining
  ;; environment. Retain the accessors for those outer native bindings,
  ;; so a copy still sees SETQ by a sibling or the enclosing function.
  (let ((env (list t)) accessors)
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

(defun el-hir-open-environment (environment)
  (if *el-lexical*
      (multiple-value-bind (names cells) (el-hir-lexical-cells environment)
        (apply #'el-hir-call 'el-open-environment (el-hir-constant names) cells))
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
  (when (getf info :interactive-spec)
    (setf (getf info :interactive-entry) (cdr entry))
    (setq entry (car entry)))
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
                            (el-emit-command (getf info :name) (el-lambda-parameters (getf info :args))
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

(defun el-defer-definition (description)
  ;; A reference obtained through symbol-function must keep its identity
  ;; across compilation, redefinition and image restore.
  (let ((info (list* :entry nil :expanding nil (copy-list description))))
    ;; Reserve the slot before the queue and wrapper share this plist.
    (when (getf info :interactive-spec) (setf (getf info :interactive-entry) nil))
    (push info (car *el-deferred-functions*))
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
  (loop for (object . old) in saved
        always (if (consp object)
                   (and (el-eq (car object) (car old)) (el-eq (cdr object) (cdr old)))
                   (and (= (length object) (length old))
                        (every (if (el-vector-p object) #'el-eq #'eql) object old)))))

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

(defun el-lower-lambda (name arguments body environment)
  (let* ((parameters (el-lambda-parameters arguments :invalid))
         (computed (when (el-guest-form-p (car body) ":documentation")
                     (el-arity (car body) 1 1)
                     ;; Protect the following declarations across expansion.
                     (setq body (copy-list body))
                     (el-lower (second (pop body)) environment)))
         (doc (when (and (not computed) (el-string-p (car body)) (cdr body)) (pop body)))
         interactive declarations)
    (loop while (or (el-guest-form-p (car body) "declare")
                    (el-guest-form-p (car body) "interactive"))
          do (if (el-guest-form-p (car body) "interactive")
                 (setq interactive (pop body))
                 (push (pop body) declarations)))
    ;; During source bootstrap, leave closed definitions unexpanded until
    ;; their macros are available. Lexical closures stay in the enclosing
    ;; HIR unit and share its ordinary capture cells.
    (let* ((closed (and (not environment) (not *el-eval-bindings*)
                        (or (eq *el-library-initializer* miricl-compiler::*hir-function*)
                            (not (miricl-compiler::hir-function-parent miricl-compiler::*hir-function*)))))
           (defer (and *el-deferred-functions* closed))
           (argument-form (and (consp (cdr interactive)) (not (el-string-p (second interactive)))
                               (second interactive)))
           (info (when (or doc computed defer (eq parameters :invalid)
                           (miricl:target-case (:wasi (eq *el-evaluation-mode* :native)) (t nil))
                           (and *el-compiling-library* interactive)
                           (and *el-lambda-metadata* (or closed interactive)))
                   (list :name name :args arguments :doc doc :interactive interactive
                         :declarations (nreverse declarations) :mode *el-evaluation-mode*
                         :lexical *el-lexical* :file *el-source-file*))))
      ;; Keep the public declaration for interactive-form. A replacement
      ;; installed by the user may still need the original lexical scope.
      (when (and *el-compiling-library* argument-form)
        (setf (getf info :interactive-spec) argument-form))
      (when (and *el-lexical* argument-form info *el-local-specials* (or computed (not defer)))
        (setf (getf info :specials) *el-local-specials*))
      (cond ((eq parameters :invalid)
             (el-hir-call 'el-invalid-lambda (el-hir-lambda-info info environment)))
            ((or computed (and *el-lexical* argument-form info (or environment *el-eval-bindings*)))
             (let ((doc (or computed (el-hir-constant doc))))
               (if (and *el-lexical* *el-compiling-library* (eq *el-evaluation-mode* :native)
                        (miricl:target-case (:wasi nil) (t t)))
                   (el-hir-open-factory name parameters body environment doc info)
                   (el-hir-call 'el-note-open-lambda (el-emit-lambda name parameters body environment)
                                doc (el-hir-open-environment environment)
                                (el-hir-constant (or body '(nil))) (el-hir-lambda-info info environment)))))
            (defer
             (el-hir-call 'el-defer-definition
                          (el-hir-constant (list* :body body :specials *el-local-specials* info))))
            ;; Commands defined after startup need an interactive spec too.
            (info (el-hir-call 'el-note-lambda (el-emit-lambda name parameters body environment)
                               (el-hir-lambda-info info environment)))
            (t (let ((fn (el-emit-lambda name parameters body environment)))
                 (if (eq *el-evaluation-mode* :native)
                     (el-hir-call 'el-note-native-parameters fn (el-hir-constant parameters))
                     fn)))))))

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
                   (el-body (copy-list (cdr clause))
                            (if var (el-hir-bind var (el-hir-argument 0) environment)
                                environment))))))
        (if (eq condition (el-intern ":success"))
            (setq success handler)
            (let ((names (if (symbolp condition) (list condition) condition)))
              (el-list-length names)
              (unless (every #'symbolp names) (el-error "Expected condition names"))
              (push (el-hir-constant (copy-list names)) handlers)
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
         (doc (when (and (el-string-p (car body)) (cdr body)) (car body)))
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
  (destructuring-bind (entry form names mode lexical specials) site
    (unless entry
      (el-list-length form)
      (unless (el-indirect (car form)) (el-signal "void-function" (list (car form))))
      (let ((*el-evaluation-mode* mode) (*el-lexical* lexical)
            (*el-local-specials* specials) (*el-current-range* nil)
            (*el-source-ranges* nil) (*el-lowering-path* nil) (*el-current-function* nil)
            (*el-eval-bindings* (loop for name in names collect (cons name (gensym)))))
        (progv (list (el-intern "lexical-binding"))
            (list (el-binding-value (el-intern "lexical-binding") lexical))
          (setq entry (el-load-code (el-compile-form (el-macroexpand form nil t) nil)))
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
        (when (and (eq (assoc name environment) entry)
                   (not (miricl-compiler::hir-binding-special-p (cdr entry)))
                   (not (rassoc name *el-eval-bindings*)))
          (push name names)
          (push (if (member entry *el-open-bindings*)
                    (miricl-compiler::hir-read-variable name environment)
                    (el-hir-accessor name environment)) cells))))
    (dolist (entry *el-eval-bindings*)
      (unless (assoc (car entry) environment)
        (push (car entry) names)
        (push (miricl-compiler::hir-read-variable (cdr entry) environment) cells)))
    (values names cells)))

(defun el-lower-late-call (form environment)
  (multiple-value-bind (names cells) (el-hir-lexical-cells environment)
    (apply #'el-hir-call 'el-late-call
           (el-hir-constant (list nil form names *el-evaluation-mode* *el-lexical* *el-local-specials*))
           cells)))

(defun el-lower-call (form environment candidate)
  ;; Resolve the operator before evaluating arguments. An argument can
  ;; redefine it, but only a later call will observe that change.
  ;; A file compiler resolves macros in the build environment. A remaining
  ;; forward reference is a function call, even if its binding is installed
  ;; later. Only interactive code can wait for an unknown macro definition.
  (when (and (not *el-compiling-library*)
             (symbolp (car form)) (not (eq (car form) *el-current-function*))
             (not candidate)
             (miricl-compiler::hir-function-parent miricl-compiler::*hir-function*))
    (return-from el-lower-call (el-lower-late-call form environment)))
  ;; The build-time binding only selects a resolver. It looks up the
  ;; actual callable in the target image at each invocation. No primitive
  ;; object or assumption about a future definition escapes into the HIR.
  (let* ((operator (car form))
         (args (cdr form))
         (function
           (cond ((symbolp operator)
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
    (el-hir-invoke function (loop for arg in args collect (el-lower arg environment)))))

(defun el-self-evaluating-p (form)
  (if (symbolp form)
      (or (null form) (eq form t) (el-keyword-p form))
      (atom form)))

(defun el-lower-expanded (form environment)
  (cond
    ((el-self-evaluating-p form) (el-hir-constant form))
    ((symbolp form) (el-hir-variable (el-check-symbol form) environment))
    (t
     (el-list-length form)
     ;; A child macro can destructively change the parent after validation.
     ;; Snapshot just the list we traverse. Keep original operands for
     ;; source locations, cycle checks, quoted data and deferred definitions.
     (let* (op candidate
            (form (case (multiple-value-setq (op candidate) (el-operator (car form)))
                    ((:quote :function :lambda :defun :defsubst :defmacro) form)
                    (otherwise (copy-list form))))
            (args (cdr form)))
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
         (otherwise (el-lower-call form environment candidate)))))))

(defun el-form-range (form)
  (or (and *el-source-ranges* (gethash form *el-source-ranges*)) *el-current-range*))

(defun el-lower (form environment)
  (if (atom form)
      (el-lower-expanded form environment)
      (let* ((expanded (if *el-file-expander* (funcall *el-file-expander* form)
                           (el-macroexpand form nil t)))
             (*el-current-range* (el-form-range form)))
        (when (member form *el-lowering-path* :test #'eq)
          (el-signal "circular-list" (list form)))
        (let ((*el-lowering-path* (cons form *el-lowering-path*)))
          (el-hir-at-source form environment (lambda () (el-lower-expanded expanded environment)))))))

(defun el-compile-form (expanded debug)
  (el-hir-payload
   (mapcar #'cdr *el-eval-bindings*)
   (lambda ()
     (let ((environment (el-bind-eval-cells)))
       (el-hir-at-source expanded environment
                         (lambda () (el-lower-expanded expanded environment)))))
   debug))

(defun el-literal-form-p (form)
  ;; FUNCTION of a lambda still has to construct a closure in this
  ;; environment. An existing function object is already the value.
  (or (el-self-evaluating-p form)
      (and (consp form) (consp (cdr form)) (null (cddr form))
           (case (el-operator (car form))
             (:quote t)
             (:function (not (el-guest-form-p (second form) "lambda")))))))

(defun el-literal-value (form)
  (if (consp form) (second form) form))

(defun el-run-form (form cells debug)
  (let* ((*el-current-range* (el-form-range form))
         (expanded (el-macroexpand form nil t))
         (op (and (consp expanded) (el-operator (car expanded)))))
    (cond
      ;; Avoid compiling a one-use wrapper around a literal. Leave malformed
      ;; quotes to normal validation and retain source steps under the debugger.
      ((and (not debug) (el-literal-form-p expanded)) (el-literal-value expanded))
      ;; A bare variable needs just the same lookup as el-hir-variable.
      ;; Explicit eval environments retain the first matching lexical cell.
      ((and (not debug) (symbolp expanded))
       (el-check-symbol expanded)
       (loop for (name) in *el-eval-bindings* for cell in cells
             when (eq name expanded) return (el-read-eval-cell cell)
             finally (return (el-value expanded))))
      ;; For example, defcustom evaluates (funcall (function CLOSURE)).
      ;; Invoke the current binding with the original objects, without
      ;; compiling a wrapper or expanding any operand speculatively.
      ((and (not debug) (not *el-file-expander*) (not op) (consp expanded)
            (or (symbolp (car expanded)) (functionp (car expanded)))
            (el-list-length expanded) (every #'el-literal-form-p (cdr expanded)))
       (el-apply (car expanded) (mapcar #'el-literal-value (cdr expanded))))
      ((member op '(:progn :eval-and-compile :eval-when-compile))
       ;; Top-level definitions take effect before expanding their siblings.
       (el-list-length expanded)
       (when (member expanded *el-lowering-path*) (el-signal "circular-list" (list expanded)))
       (let ((*el-lowering-path* (cons expanded *el-lowering-path*)) (value nil))
         (dolist (child (copy-list (cdr expanded)) value)
           (setq value (el-run-form child cells debug)))))
      (t
       (let ((entry (el-load-code (el-compile-form expanded debug))))
         (values (apply entry cells)))))))

(defun eval-form (form &optional lexical)
  "Evaluate a guest datum. Non-nil LEXICAL selects lexical binding.
A cons specifies the lexical environment."
  (let ((*el-lexical* (not (null lexical)))
        (*el-local-specials* nil) (*el-eval-bindings* nil)
        (*el-lowering-path* nil) (*el-current-range* nil)
        (*el-source-ranges* nil) (*el-source-file* nil) (cells nil))
    (when (consp lexical)
      (el-list-length lexical)
      (dolist (entry lexical)
        (if (symbolp entry)
            (push (el-check-symbol entry) *el-local-specials*)
            (progn
              (unless (consp entry) (el-wrong-type "consp" entry))
              (push (cons (el-writable-symbol (car entry)) (gensym)) *el-eval-bindings*)
              (push (el-eval-cell entry) cells)))))
    (setq *el-eval-bindings* (nreverse *el-eval-bindings*))
    (el-run-form form (nreverse cells) nil)))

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
    (when compiled
      (let ((original (el-lambda-info fn)))
        (when (getf original :interactive-entry)
          (setf (getf info :interactive-spec) (getf original :interactive-spec)
                (getf info :interactive-entry) (getf original :interactive-entry)))))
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
        (multiple-value-bind (form end eof) (read-elisp source position)
          (when eof (return value))
          (setq position end)
          (when (or (not include) (funcall include form))
            (setq value (el-run-form form nil debug))))))))
