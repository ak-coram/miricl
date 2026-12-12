(in-package :miriclj)

(defvar *template-counter* 0)
(defvar *template-symbols*)

(defun macro-call (at name &rest args)
  (derived-form at :list (cons (derived-form at :symbol name) args)))

(defun special-form-name-p (name)
  (member name '("if" "let*" "letfn*" "loop*" "fn*" "recur" "do" "quote" "var" "def"
                 "throw" "try" "catch" "handle" "restart" "finally" "&" "new" "set!" "." "case*" "deftype*"
                 "reify*" "monitor-enter" "monitor-exit" "clojure.core/import*") :test #'equal))

(defcore "special-symbol?" (1 1) (value)
  (clj-bool (and (named-value-p value) (eq :symbol (named-value-kind value))
                 (special-form-name-p (named-value-text value)))))

(defun template-name (name)
  (cond ((special-form-name-p name) name)
        ((or (js-name-p name) (dot-name-p name)) name)
        ((and (plusp (length name)) (char= (char name (1- (length name))) #\#)
              (null (position #\/ name)))
         (or (gethash name *template-symbols*)
             (setf (gethash name *template-symbols*)
                   (format nil "~A__~D__auto__" (subseq name 0 (1- (length name)))
                           (incf *template-counter*)))))
        (t (resolve-qualified name))))

(defun template-collection (kind &rest pieces)
  (let ((items (loop for piece in pieces append (data-items piece))))
    (cond ((value-equal kind (keyword-value "js-object")) (js-literal-code :js-object items))
          ((value-equal kind (keyword-value "js-array")) (js-literal-code :js-array items))
          (t (make-data (cond ((value-equal kind (keyword-value "list")) :list)
                              ((value-equal kind (keyword-value "vector")) :vector)
                              ((value-equal kind (keyword-value "map")) :map)
                              ((value-equal kind (keyword-value "set")) :set)
                              (t (raise-clj :argument "Unknown syntax-quote collection kind")))
                        items)))))

(defun template-argument (form)
  (unless (= 2 (length (form-value form))) (compile-error-at form "Expected one template argument"))
  (second (form-value form)))

(defun expand-template (form &optional (depth 0))
  ;; Reading nested syntax quotes expands their results again. Bound the total
  ;; work across those expansions as well as the resulting tree's depth.
  (when (or (> depth 128) (minusp (decf *template-work-left*)))
    (compile-error-at form "Syntax quote exceeds form size or nesting limit"))
  (let ((op (operator-name form)) (kind (form-kind form)))
    (cond
      ((equal op "unquote") (template-argument form))
      ((equal op "unquote-splicing") (compile-error-at form "Splicing requires an enclosing collection"))
      ((member kind '(:list :map :set :vector :js-array :js-object))
       (let ((parts
               (loop for item in (form-value form) collect
                 (if (equal (operator-name item) "unquote-splicing")
                     (template-argument item)
                     (derived-form item :vector (list (expand-template item (1+ depth))))))))
         (let ((result (apply #'macro-call form "miriclj.internal/template"
                              (derived-form form :keyword (string-downcase (symbol-name kind))) parts)))
           (if (form-meta form)
               (macro-call form "clojure.core/with-meta" result
                           (macro-call form "quote" (value-form (form-meta form) form)))
               result))))
      ((eq kind :symbol)
       (macro-call form "quote" (derived-form form :symbol (template-name (form-value form))
                                               (form-meta form))))
      (t (macro-call form "quote" form)))))

(defun read-template (form)
  (let ((*template-symbols* (make-hash-table :test 'equal)))
    (expand-template form)))

(defun language-macro-var (name)
  (let ((var (find-var (resolve-qualified name))))
    (when (and var (clj-var-macro-p var)) var)))

(defun expand-language-once (form lexical-names)
  (let ((op (operator-name form)))
    (cond
      ((or (null op) (member op lexical-names :test #'equal)) form)
      (t (let* ((other (if *expand-hook* (funcall *expand-hook* form lexical-names) form))
                (var (and (eq form other) (language-macro-var op))))
           (check-var-access var form)
           (cond ((and var (stringp (clj-var-macro-p var)))
                  ;; A bootstrap macro changes only its operator. Keep each
                  ;; operand's original source position for lowering/debugging.
                  (derived-form form :list
                    (cons (derived-form (car (form-value form)) :symbol (clj-var-macro-p var))
                          (cdr (form-value form))) (form-meta form)))
                 (var
                  (let ((environment (make-data :map (loop for name in
                                                    (remove-duplicates lexical-names :test #'equal :from-end t)
                                                    append (list (%name :symbol name) t)))))
                    (value-form (apply #'invoke-value (var-value var) (quoted-value form)
                                    environment (mapcar #'quoted-value (rest (form-value form))))
                                form)))
                 (t other)))))))

(defun expand-value-once (value)
  ;; Only the operator is inspected unless a macro actually consumes the
  ;; operands. Preserve the object and its unforced subforms on a miss.
  (when (or (kindp value :list) (kindp value :seq))
    (let* ((cursor (seq-value value)) (op (seq-first cursor))
           (var (and (named-value-p op) (eq :symbol (named-value-kind op))
                     (language-macro-var (named-value-text op)))))
      (when var
        (return-from expand-value-once
          (if (stringp (clj-var-macro-p var))
              (cons-value (%name :symbol (clj-var-macro-p var)) (seq-tail cursor))
              (apply-values (var-value var) value nil (seq-tail cursor)))))))
  value)

(defun expand-code-value (value once)
  (with-evaluation-depth
    (loop repeat 64 for current = value then next
          for next = (expand-value-once current)
          when (or once (eq current next)) return next
          finally (raise-clj :compile "Macro expansion limit exceeded"))))

(defcore "macroexpand-1" (1 1) (value) (expand-code-value value t))
(defcore "macroexpand" (1 1) (value) (expand-code-value value nil))

(defun language-expand (form lexical-names)
  (loop repeat 64 for current = form then next
        for next = (expand-language-once current lexical-names)
        when (eq current next) return current
        do (when (minusp (decf *macro-expansions-left*))
             (compile-error-at form "Macro expansion work limit exceeded"))
        finally (compile-error-at form "Macro expansion limit exceeded")))

(defun macro-parameters (params)
  (unless (eq (form-kind params) :vector) (compile-error-at params "Expected macro parameter vector"))
  (derived-form params :vector (list* (derived-form params :symbol "&form")
                                      (derived-form params :symbol "&env") (form-value params))))

(defun lower-language-macro (form environment)
  (let* ((spec (rest (form-value form))) (name (first spec)))
    (unless (and name (eq (form-kind name) :symbol) (not (find #\/ (form-value name))))
      (compile-error-at form "Expected an unqualified macro name"))
    (multiple-value-bind (body meta) (function-declaration form name (rest spec))
      (let* ((qualified (qualified-name *current-namespace* (form-value name)))
             (*debug-region* (region-option name meta "miriclj/debug" *debug-region*))
             (*native-disassembly* (region-option name meta "miriclj/native-disassembly" *native-disassembly*))
             (*definition-name* (binding-name name))
             (cases
               (if (eq :vector (form-kind (first body)))
                   (cons (macro-parameters (first body)) (rest body))
                   (loop for clause in body collect
                     (let ((parts (form-value clause)))
                       (unless (and (eq (form-kind clause) :list) parts)
                         (compile-error-at clause "Expected macro arity"))
                       (derived-form clause :list (cons (macro-parameters (first parts)) (rest parts))))))))
        (at-expression form form environment
          (lambda ()
            (let ((callable (lower-fn form cases environment)))
              (predeclare-var qualified)
              (named-hir 'define-var (constant-hir qualified)
                         (lower-definition-metadata form meta environment t) callable (constant-hir t)))))))))

(defun install-frontend-macro (name operator)
  (install-qualified-var (qualified-name "clojure.core" name)
    (lambda (form environment &rest arguments)
      (declare (ignore form environment))
      (make-data :list (cons (%name :symbol operator) arguments)))
    operator))

(install-frontend-macro "fn" "fn*")
(install-frontend-macro "let" "let*")
(install-frontend-macro "loop" "loop*")
(install-frontend-macro "handler-bind" "miriclj.internal/handler-bind")
(install-frontend-macro "restart-case" "miriclj.internal/restart-case")
(install-frontend-macro "defn" "miriclj.internal/defn")
(install-frontend-macro "defmacro" "miriclj.internal/defmacro")
(install-frontend-macro "defprotocol" "miriclj.internal/defprotocol")
(install-frontend-macro "deftype" "miriclj.internal/deftype")
(install-frontend-macro "defrecord" "miriclj.internal/defrecord")
(install-frontend-macro "reify" "miriclj.internal/reify")
(install-frontend-macro "extend-type" "miriclj.internal/extend-type")
(install-frontend-macro "extend-protocol" "miriclj.internal/extend-protocol")
(install-frontend-macro "ns" "miriclj.internal/ns")

(install-var "miriclj.internal" "template" #'template-collection)
