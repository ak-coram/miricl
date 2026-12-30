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
        (t (or (first (resolved-builtin-type name)) (resolve-qualified name)))))

(defun template-collection (kind &rest pieces)
  (let ((items (loop for piece in pieces append (data-items piece))))
    (cond ((value-equal kind (keyword-value "js-object")) (js-literal-code :js-object items))
          ((value-equal kind (keyword-value "js-array")) (js-literal-code :js-array items))
          (t (make-data (cond ((value-equal kind (keyword-value "list")) :list)
                              ((value-equal kind (keyword-value "vector")) :vector)
                              ((value-equal kind (keyword-value "map")) :map)
                              ((value-equal kind (keyword-value "set")) :set)
                              ((value-equal kind (keyword-value "queue")) :queue)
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
      ((equal op "clojure.core/unquote") (template-argument form))
      ((equal op "clojure.core/unquote-splicing") (compile-error-at form "Splicing requires an enclosing collection"))
      ((member kind '(:list :map :set :vector :queue :js-array :js-object))
       (let ((parts
               (loop for item in (form-value form) collect
                 (if (equal (operator-name item) "clojure.core/unquote-splicing")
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

(defun check-hook-result (result invocation)
  ;; A custom frontend hook hands syntax directly to lowering, bypassing
  ;; VALUE-FORM. Check it before examining an operator or traversing a spine.
  (let ((remaining 65536) (*diagnostic-kind* :macro-result))
    (labels ((invalid (detail)
               (compile-error-at invocation "Invalid expansion hook result. ~A" detail))
             (visit (node depth)
               (when (or (> depth 128) (minusp (decf remaining)))
                 (invalid "Code exceeds form size or nesting limit"))
               (unless (and (form-p node) (stringp (form-file node))
                            (typep (form-line node) '(integer 1 *))
                            (typep (form-column node) '(integer 1 *))
                            (or (not (or (form-start node) (form-end node)))
                                (and (typep (form-start node) '(unsigned-byte 30))
                                     (typep (form-end node) '(unsigned-byte 30))
                                     (<= (form-start node) (form-end node))
                                     (or (not *diagnostic-reader*)
                                         (not (eq (source-reader-stamp *diagnostic-reader*) (form-stamp node)))
                                         (let ((base (source-reader-base *diagnostic-reader*)))
                                           (<= base (form-start node) (form-end node)
                                               (+ base (length (source-reader-text *diagnostic-reader*))))))))
                            (or (not (form-meta node)) (map-value-p (form-meta node))))
                 (invalid "Expected a Clojure form"))
               (let ((items (form-value node)))
                 (case (form-kind node)
                   ((:symbol :keyword)
                    (unless (and (stringp items) (plusp (length items))) (invalid "Expected a name")))
                   (:literal nil)
                   ((:list :map :vector :set :queue :js-array :js-object)
                    (let ((odd nil))
                      (loop while (consp items) do
                        (setf odd (not odd))
                        (visit (pop items) (1+ depth)))
                      (when items (invalid "Expected a proper list of forms"))
                      (when (and odd (member (form-kind node) '(:map :js-object)))
                        (invalid "Missing value for the last key"))))
                   (t (invalid "Unknown syntax kind"))))))
      (visit result 0)))
  result)

(defun begin-expansion (op source kind)
  (car (push (expansion-step op source kind) *diagnostic-steps*)))

(defun finish-expansion (step output)
  (setf (expansion-step-status step) :expanded
        (expansion-step-output step) output))

(defun invoke-language-macro (var form lexical-names)
  (let* ((environment (make-data :map (loop for name in
                                           (remove-duplicates lexical-names :test #'equal :from-end t)
                                           append (list (%name :symbol name) t))))
         (function (var-value var))
         (origins (make-hash-table :test 'eq))
         ;; A macro can use &form to report the call site without adding
         ;; location metadata to its operands or to user-quoted data.
         (whole (let* ((*argument-origins* origins) (call (quoted-value form))
                       (located (with-value-meta call
                                  (value-assoc (value-meta call)
                                    (keyword-value "file") (form-file form)
                                    (keyword-value "line") (form-line form)
                                    (keyword-value "column") (form-column form)))))
                  (setf (gethash located origins) form)
                  located))
         (operands (let ((*argument-origins* origins)) (mapcar #'quoted-value (rest (form-value form)))))
         (result (let ((*expanding-macro* function))
                   (apply #'invoke-value function whole environment operands))))
    (setf (expansion-step-status (first *diagnostic-steps*)) :invalid-result)
    (value-form result form origins)))

(defun expand-language-once (form lexical-names)
  (let ((op (operator-name form)))
    (when (or (null op) (member op lexical-names :test #'equal))
      (return-from expand-language-once form))
    (when *expand-hook*
      (let* ((*diagnostic-phase* :macroexpansion) (*diagnostic-form* form)
             (step (begin-expansion op form :hook))
             (other (funcall *expand-hook* form lexical-names)))
        ;; A hook can mutate the input and return that same object.
        (setf (expansion-step-status step) :invalid-result)
        (check-hook-result other form)
        (if (eq other form)
            (pop *diagnostic-steps*)
            (return-from expand-language-once (finish-expansion step other)))))
    (let ((var (language-macro-var op)))
      (unless var (return-from expand-language-once form))
      (check-var-access var (first (form-value form)))
      (let* ((*diagnostic-phase* :macroexpansion) (*diagnostic-form* form)
             (step (begin-expansion op form :macro))
             (bootstrap (clj-var-macro-p var)))
        (finish-expansion step
          (if (stringp bootstrap)
              ;; Only the operator is generated. Keep operand occurrences.
              (derived-form form :list
                (cons (derived-form (car (form-value form)) :symbol bootstrap
                                    (form-meta (car (form-value form))))
                      (cdr (form-value form))) (form-meta form))
              (invoke-language-macro var form lexical-names)))))))

(defun expand-value-once (value)
  ;; Only the operator is inspected unless a macro actually consumes the
  ;; operands. Preserve the object and its unforced subforms on a miss.
  (when (or (kindp value :list) (kindp value :seq))
    (let* ((cursor (seq-value value)) (op (seq-first cursor))
           (var (and (named-value-p op) (eq :symbol (named-value-kind op))
                     (language-macro-var (named-value-text op)))))
      (when var
        (let* ((*diagnostic-phase* :macroexpansion)
               (step (begin-expansion (named-value-text op) nil :macro))
               (result
                 (if (stringp (clj-var-macro-p var))
                     (cons-value (%name :symbol (clj-var-macro-p var) (value-meta op)) (seq-tail cursor))
                     (let ((*expanding-macro* (var-value var)))
                       (apply-values *expanding-macro* value nil (seq-tail cursor))))))
          ;; A computed expansion can be a lazy sequence. Do not read it
          ;; here, even to capture an expansion preview.
          (finish-expansion step nil)
          (return-from expand-value-once result)))))
  value)

(defun expand-code-value (value once)
  (with-evaluation-depth
    (loop repeat 64 for current = value then next
          for next = (expand-value-once current)
          when (or once (eq current next)) return next
          finally (let ((*diagnostic-kind* :macro-limit) (*diagnostic-phase* :macroexpansion))
                    (raise-clj :compile "Macro expansion limit exceeded")))))

(defun macroexpand-value (value once)
  (let ((*diagnostic-steps* *diagnostic-steps*) (*diagnostic-operation* :macroexpand))
    (expand-code-value value once)))

(defcore "macroexpand-1" (1 1) (value) (macroexpand-value value t))
(defcore "macroexpand" (1 1) (value) (macroexpand-value value nil))

(defun language-expand (form lexical-names)
  (loop repeat 64 for current = form then next
        for next = (expand-language-once current lexical-names)
        when (eq current next) return current
        do (when (minusp (decf *macro-expansions-left*))
             (let ((*diagnostic-kind* :macro-limit) (*diagnostic-phase* :macroexpansion))
               (compile-error-at form "Macro expansion work limit exceeded")))
        finally (let ((*diagnostic-kind* :macro-limit) (*diagnostic-phase* :macroexpansion))
                  (compile-error-at form "Macro expansion limit exceeded"))))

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
(install-frontend-macro "definterface" "miriclj.internal/definterface")
(install-frontend-macro "proxy" "miriclj.internal/proxy")
(install-frontend-macro "deftype" "miriclj.internal/deftype")
(install-frontend-macro "defrecord" "miriclj.internal/defrecord")
(install-frontend-macro "reify" "miriclj.internal/reify")
(install-frontend-macro "extend-type" "miriclj.internal/extend-type")
(install-frontend-macro "extend-protocol" "miriclj.internal/extend-protocol")
(install-frontend-macro "ns" "miriclj.internal/ns")

(defun parse-target-clauses (clauses syntax)
  ;; Namespace discovery passes positioned syntax, while macros receive
  ;; language values. Never evaluate an operand to find its target.
  (let ((arms nil))
    (loop for tail on clauses by #'cddr
          for key = (if syntax (quoted-value (first tail)) (first tail))
          for name = (and (named-value-p key) (eq :keyword (named-value-kind key))
                          (named-value-text key)) do
      (unless (member name '("node" "browser" "wasi" "portable" "default") :test #'equal)
        (raise-clj :argument "miriclj/target-case expected :node, :browser, :wasi, :portable or :default, got ~A"
                   (pr-value key)))
      (unless (rest tail)
        (raise-clj :argument "miriclj/target-case needs an expression after :~A" name))
      (when (assoc name arms :test #'equal)
        (raise-clj :argument "Duplicate miriclj/target-case clause :~A" name))
      (push (cons name (second tail)) arms))
    (nreverse arms)))

(defun selected-target-clauses (clauses &optional syntax)
  (let* ((arms (parse-target-clauses clauses syntax))
         (target #+miricl (miricl:build-target) #-miricl :portable)
         (hosts (cond ((eq target :all) '("browser" "node" "wasi"))
                      ((listp target) (mapcar #'string-downcase target))))
         (default (assoc "default" arms :test #'equal)))
    (if hosts
        (values (append (loop for arm in arms when (member (car arm) hosts :test #'equal) collect arm)
                        (when default (list default))) t)
        ;; Test the pair, as nil and false are both valid expressions.
        (list (or (assoc (string-downcase target) arms :test #'equal) default
                  (raise-clj :argument "miriclj/target-case has no match for ~A and no :default"
                             (string-downcase target)))))))

(defun expand-target-case (form environment &rest clauses)
  (declare (ignore form environment))
  (multiple-value-bind (arms dynamic) (selected-target-clauses clauses)
    (if dynamic
        ;; CASE evaluates HOST-KIND once, keeps result expressions in tail
        ;; position and reports the unmatched host if no default was given.
        (make-data :list
          (list* (%name :symbol "clojure.core/case")
                 (make-data :list (list (%name :symbol "miriclj/host-kind")))
                 (loop for (name . body) in arms
                       append (if (equal name "default") (list body) (list (keyword-value name) body)))))
        (cdar arms))))

(define-var "miriclj/target-case"
  (value-assoc nil (keyword-value "arglists") (parameter-vectors '((& clauses)))
                   (keyword-value "doc")
                   "Choose a :node, :browser, :wasi, :portable or :default expression at compile time. Multi-host builds dispatch on (miriclj/host-kind) at runtime.")
  #'expand-target-case t)

(install-var "miriclj.internal" "template" #'template-collection)
