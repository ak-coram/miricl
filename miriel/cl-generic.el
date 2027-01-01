;;; Generic functions backed by the miricl MOP.  -*- lexical-binding: t; -*-

(defmacro cl-defgeneric (name args &rest definitions)
  "Define generic NAME, with optional methods and a default implementation."
  (when (and (eq (car-safe name) 'setf) (featurep 'gv))
    (setq name (gv-setter (cadr name))))
  (miriel--check-arguments args)
  (let ((doc (and (stringp (car definitions)) (pop definitions)))
        (describe (fboundp 'cl--generic-make))
        options methods declarations)
    (while (or (keywordp (car-safe (car definitions)))
               (eq (car-safe (car definitions)) 'declare))
      (let ((item (pop definitions)))
        (cond
         ((eq (car item) :documentation) (setq doc (cadr item)))
         ((eq (car item) 'declare)
          (when (boundp 'defun-declarations-alist)
            (dolist (declaration (cdr item))
              (let ((handler (cadr (assq (car declaration) defun-declarations-alist))))
                (when handler
                  (push (apply handler name args (cdr declaration)) declarations))))))
         ((eq (car item) :method)
          (push (cons 'cl-defmethod (cons name (cdr item))) methods))
         (t (push item options)))))
    (setq options (nreverse options))
    ;; Help needs the original parameters, before dispatch simplifies them.
    ;; Evaluate a computed docstring once, when the definition is installed.
    (when describe
      (setq doc (if (consp doc)
                    `(help-add-fundoc-usage ,doc ',args)
                  (help-add-fundoc-usage doc args))))
    `(progn
       (,(if describe 'miriel--describe-generic 'miriel--generic)
        ',name ',(miriel--generic-arguments args) ,doc
        ',(if describe options (cdr (assq :argument-precedence-order options))))
       ,@(nreverse methods)
       ,@(and definitions (list `(cl-defmethod ,name ,args ,@definitions)))
       ,@(nreverse declarations)
       ',name)))

(defun miriel--generic-arguments (args)
  ;; GNU cl-function binds destructured arguments and keywords in the
  ;; method body. Dispatch only needs the public arity.
  (let (parameters)
    (while args
      (let ((arg (pop args)))
        (cond ((eq arg '&key)
               (unless (memq '&rest parameters)
                 (push '&rest parameters)
                 (push (make-symbol "keys") parameters))
               (setq args nil))
              ((eq arg '&aux) (setq args nil))
              ((consp arg)
               (push (if (and (memq '&optional parameters) (symbolp (car arg)))
                         (car arg)
                       (make-symbol "arg"))
                     parameters))
              (t (push arg parameters)))))
    (nreverse parameters)))

(defun miriel--method-type (type)
  ;; A bare symbol in (eql SYMBOL) denotes the symbol itself.
  (if (and (eq (car-safe type) 'eql)
           (= (length type) 2) (consp (cadr type)))
      `(list 'eql ,(cadr type))
    (list 'quote type)))

(defmacro cl-defmethod (name &rest definition)
  "Install a method on NAME.  Dispatch on all required arguments."
  (when (and (eq (car-safe name) 'setf) (featurep 'gv))
    (setq name (gv-setter (cadr name))))
  (let* ((extra (when (eq (car definition) :extra) (pop definition) (pop definition)))
         (qualifier (when (keywordp (car definition)) (pop definition)))
         (args (if definition (pop definition) (error "Missing argument list")))
         (describe (fboundp 'cl--generic-make))
         params types contexts specs)
    (miriel--check-arguments args)
    (while (and args (not (memq (car args) '(&context &optional &rest &key &aux))))
      (let* ((item (pop args))
             (type (if (consp item)
                       (if (= (length item) 2) (cadr item)
                         (error "Invalid method argument %S" item))
                     t)))
        (push (if (consp item) (car item) item) params)
        (when describe (push type specs))
        (push (miriel--method-type type) types)))
    (when (eq (car args) '&context)
      (pop args)
      (while (consp (car args))
        (let* ((spec (pop args))
               (rewrite (and (symbolp (car spec))
                             (get (car spec) 'cl-generic--context-rewriter))))
          (when rewrite (setq spec (apply rewrite (cdr spec))))
          (unless (= (length spec) 2) (error "Invalid context %S" spec))
          (when describe (push (cons (cons '&context (car spec)) (cadr spec)) specs))
          (push `(list ',(car spec) ,(miriel--method-type (cadr spec))
                       (lambda () ,(car spec))) contexts))))
    (setq params (append (nreverse params) args))
    (let ((body `(lambda ,params ,@definition))
          (tail params))
      ;; A required argument may itself be a recursive argument list.
      ;; Standalone miriel installs the GNU argument parser via struct.el.
      (while (and tail (symbolp (car tail))) (pop tail))
      (when (or tail (memq '&key args) (memq '&aux args))
        (setq body (if (featurep 'cl-macs)
                       (list 'cl-function body)
                     (cons 'lambda (miriel--cl-arguments 'cl-none params nil definition)))))
      `(,(if describe 'miriel--describe-method 'miriel--method)
        ',name ',qualifier ',(miriel--generic-arguments params)
        (list ,@(nreverse types)) ,body (list ,@(nreverse contexts)) ,extra
        ,@(when describe (list (list 'quote (nreverse specs))))))))

;; The editor's help and load-history consumers use GNU records. Keep
;; the original closures and specializer forms in those records. CLOS
;; receives the evaluated EQL values.
(static-when (fboundp 'cl--generic-make)
  (defun miriel--describe-generic (name args doc options)
    ;; Keep the editor's record, but discard old methods when the
    ;; generic was unbound before this declaration.
    (let ((bound (fboundp name)))
      (miriel--generic name args nil (cdr (assq :argument-precedence-order options)))
      ;; As with GNU's defalias, only an explicit declaration publishes
      ;; this property.  Xref uses it to distinguish implicit generics.
      (put name 'function-documentation doc)
      (let ((generic (cl-generic-ensure-function name t)))
        (unless bound
          (setf (cl--generic-dispatches generic) nil)
          (setf (cl--generic-method-table generic) nil))
        (setf (cl--generic-options generic) options))))

  (defun miriel--describe-method (name qualifier params types body contexts extra specs
                                      &optional call-con)
    (let* ((generic (cl-generic-ensure-function name))
           (symbol (cl--generic-name generic))
           (qualifiers (append (and extra (list :extra extra)) (and qualifier (list qualifier))))
           (methods (cl--generic-method-table generic))
           (old (cl--generic-member-method specs qualifiers methods))
           (method (cl--generic-make-method specs qualifiers call-con body)))
      ;; The obsolete EIEIO interface passes a next-method continuation
      ;; as the first argument. GNU's adapter implements its dynamic scope
      ;; and missing-next convention, while CLOS selects the next method.
      (miriel--method symbol qualifier params types
                      (if call-con
                          (lambda (&rest args)
                            (apply (cl-generic-call-method
                                    generic method
                                    (and (miriel--next-method-p) #'miriel--call-next-method))
                                   args))
                        body)
                      contexts extra (cons generic method))
      (if old (setcar old method)
        (setf (cl--generic-method-table generic) (cons method methods)))
      (push (cons 'cl-defmethod (cl--generic-load-hist-format symbol qualifiers specs))
            current-load-list)
      symbol))

  (defun cl--generic-make-function (generic)
    ;; Legacy defgeneric ignores its formal arguments.
    (let ((name (cl--generic-name generic)))
      (unless (symbol-function name)
        (miriel--generic name '(&rest args) nil nil))
      (symbol-function name)))

  (defun cl-generic-define-method (name qualifiers args call-con function)
    "Install a function supplied by a method provider such as eieio-compat."
    (miriel--check-arguments args)
    (miriel--check-arguments qualifiers)
    (when (memq '&context args)
      (error "Context expressions must be compiled by cl-defmethod"))
    (unless (functionp function) (signal 'wrong-type-argument (list 'functionp function)))
    (let* ((extra (when (eq (car qualifiers) :extra)
                    (pop qualifiers)
                    (if (stringp (car qualifiers)) (pop qualifiers)
                      (error "Invalid :extra qualifier"))))
           (plain (cl--generic-split-args args))
           (types (mapcar #'cdr (car plain))))
      (when (cdr qualifiers) (error "Unsupported method qualifiers %S" qualifiers))
      (miriel--describe-method name (car qualifiers) (miriel--generic-arguments (cdr plain))
                               types function nil extra types call-con))))

(defalias 'cl-call-next-method #'miriel--call-next-method)
(defalias 'cl-next-method-p #'miriel--next-method-p)
(unless (featurep 'cl-macs) (defalias 'cl-typep #'miriel--typep))
(provide 'cl-generic)
