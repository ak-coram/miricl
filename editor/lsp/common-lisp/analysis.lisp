;;;; Semantic checks on the shared editor tree. Only descend into known
;;;; expression positions. No expansion, evaluation or interning.
(in-package #:miricl-lsp)

(defun lint-uncertain-p (items)
  ;; A dot can splice a tail into the list. Dispatch forms with a payload
  ;; can hide reader computations. Character and radix literals are single
  ;; arguments even though the scanner leaves their values opaque.
  (loop for item in items
        thereis (case (node-kind item)
                  (:atom (equal (node-text item) "."))
                  (:opaque (parts item))
                  (:prefix t))))

(defun lint-list-items (node)
  ;; Prefix nodes also have children, but those aren't list elements.
  (when (and node (eq (node-kind node) :list) (not (lint-uncertain-p (parts node))))
    (parts node)))

;; Source parameters and detached live signatures use the same ordinary
;; lambda list grammar. Inspect only the bounded spine and parameter shapes.
;; Initial values, including arbitrary objects from the live image, are data.
(defun lint-parameter-kind (item source)
  (cond (source
         (let ((text (atom-text item)))
           (cond ((not text) (when (eq :list (node-kind item)) :group))
                 ((or (zerop (length text)) (equal text ".") (eql #\: (char text 0))
                      (digit-char-p (char text 0))
                      (and (> (length text) 1) (find (char text 0) "+-.")
                           (digit-char-p (char text 1)))
                      (string-equal text "NIL") (string-equal text "T")) nil)
                 ((find #\& text)
                  (multiple-value-bind (owner name) (lint-symbol item)
                    (when (equal owner "COMMON-LISP") (find-symbol name (symbol-package '&rest)))))
                 (t :variable))))
        ((consp item) :group)
        ((and (symbolp item) item (not (eq item t)) (not (keywordp item)))
         (if (member item lambda-list-keywords) item :variable))))

(defun lint-parameter-group-p (item source mode)
  (let* ((items (if source (lint-list-items item) item))
         (var (car items)) (tail (cdr items)))
    (and items
         (or (eq :variable (lint-parameter-kind var source))
             (and (eq mode :key)
                  (let ((pair (if source (lint-list-items var) var)))
                    (and (consp pair) (consp (cdr pair)) (null (cddr pair))
                         (if source (atom-text (first pair)) (symbolp (first pair)))
                         (eq :variable (lint-parameter-kind (second pair) source))))))
         (or (null tail)
             (and (consp tail)
                  (or (null (cdr tail))
                      (and (not (eq mode :aux)) (consp (cdr tail)) (null (cddr tail))
                           (eq :variable (lint-parameter-kind (second tail) source)))))))))

(defun lint-ordinary-arity (items source)
  (let ((mode :required) (low 0) (positional 0) (variadic nil) (keys nil) (names nil))
    ;; The scanner owns finite lists. A detached live lambda list
    ;; can also be malformed, including a circular or dotted spine.
    (unless (or source (ignore-errors (list-length items))) (return-from lint-ordinary-arity nil))
    (loop do
      (when (null items)
        (return (unless (eq mode :rest)
                  (if keys (list* low keys positional (nreverse names))
                      (cons low (unless variadic positional))))))
      (unless (consp items) (return nil))
      (let* ((item (pop items)) (kind (lint-parameter-kind item source)))
        (case kind
          (&optional
           (unless (eq mode :required) (return nil))
           (setf mode :optional))
          (&rest
           (unless (member mode '(:required :optional)) (return nil))
           (setf mode :rest variadic t))
          (&key
           (unless (member mode '(:required :optional :after-rest)) (return nil))
           (setf mode :key variadic t keys :keys))
          (&allow-other-keys
           (unless (eq mode :key) (return nil))
           (setf mode :allow)
           (when keys (setf keys :open-keys)))
          (&aux
           (when (member mode '(:rest :aux)) (return nil))
           (setf mode :aux))
          ((:variable :group)
           (when (and (eq kind :group)
                      (not (and (member mode '(:optional :key :aux))
                                (lint-parameter-group-p item source mode))))
             (return nil))
           (case mode
             (:required (incf low) (incf positional))
             (:optional (incf positional))
             (:rest (setf mode :after-rest))
             (:key
              (when keys
                (let ((name (parameter-keyword item kind source)))
                  (if name (push name names) (setf keys nil)))))
             ((:after-rest :allow) (return nil))))
          (otherwise (return nil)))))))

(defun cl-signature-arity (parameters)
  (lint-ordinary-arity parameters nil))

(defun lint-empty-list-p (node)
  (when node
    (case (node-kind node)
      (:list (null (parts node)))
      (:atom
       (multiple-value-bind (owner name) (lint-symbol node)
         (and (equal owner "COMMON-LISP") (equal name "NIL")))))))

(defun lint-parameters (node)
  (when node
    (case (node-kind node)
      (:list (unless (node-incomplete node) (lint-ordinary-arity (parts node) t)))
      (:atom (when (lint-empty-list-p node) (cons 0 0))))))

(defun lint-expressions (doc forms functions)
  (dolist (node forms)
    (when (or *uses* (member (node-kind node) '(:atom :list :function)))
      (lint-form doc node functions))))

(defun lint-function-tail (doc tail functions)
  ;; Only ordinary lambda lists reach here. The default expressions of
  ;; optional, keyword and auxiliary parameters share the function scope.
  (with-usage-scope
    (let ((*variable-types* nil) (valid (lint-ordinary-bindings (first tail))))
      (unless valid (uncertain-usage))
      (dolist (spec (lint-list-items (first tail)))
        (let* ((items (lint-list-items spec)) (init (second items))
               (target (if items (first items) spec)))
          (when init (lint-form doc init functions))
          (when (and valid (or items (eq (lint-parameter-kind spec t) :variable)))
            (bind-usage (or (second (lint-list-items target)) target))
            (when (third items) (bind-usage (third items))))))
      (let ((*check-free-variables* (and valid *check-free-variables*)))
        (lint-body doc (rest tail) functions)))))

(defun lint-value-bindings (doc op args functions)
  (let* ((multiple (eq op 'multiple-value-bind))
         (sequential (eq op 'let*))
         (bindings (lint-list-items (first args)))
         (*variable-types* (unless sequential *variable-types*)))
    (unless (or bindings (lint-empty-list-p (first args))) (uncertain-usage))
    (when (and multiple (second args)) (lint-form doc (second args) functions))
    (with-usage-scope
      (dolist (spec bindings)
        (let ((items (lint-list-items spec)))
          (when (second items) (lint-form doc (second items) functions))
          (when sequential (bind-usage (or (first items) spec)))))
      (unless sequential
        (dolist (spec bindings) (bind-usage (or (first (parts spec)) spec))))
      (lint-body doc (if multiple (cddr args) (rest args)) functions))))

(defun lint-local-functions (doc op args functions)
  ;; Each frame is indexed by symbol identity and lives only for this
  ;; contour. The scanner bounds nesting independently of frame width.
  (let* ((definitions (lint-list-items (first args)))
         (frame (make-hash-table :test 'equal))
         (inner (cons frame functions)))
    (unless (or definitions (lint-empty-list-p (first args)))
      (return-from lint-local-functions (uncertain-usage)))
    (dolist (definition definitions)
      (let* ((spec (lint-list-items definition)) (site (first spec)))
        ;; A generalized function name cannot be a direct operator.
        (unless (and site (eq :list (node-kind site)))
          (unless (atom-text site) (return-from lint-local-functions (uncertain-usage)))
          (multiple-value-bind (owner name) (lint-symbol site)
            (unless (and owner name) (return-from lint-local-functions (uncertain-usage)))
            (let ((key (cons owner name)))
              (when (gethash key frame)
                (lint-finding site "duplicate-binding" "This local name is already bound in the same list.")
                (return-from lint-local-functions (uncertain-usage)))
              (setf (gethash key frame)
                    (if (eq op 'macrolet) :macro
                        (or (lint-parameters (second spec)) :function))))))))
    (with-usage-scope
      (flet ((introduce ()
               (dolist (definition definitions)
                 (let ((name (first (parts definition))))
                   (cond ((atom-text name) (bind-usage name t))
                         ((and *reference-sites* (setter-site name))
                          (bind-usage (setter-site name) :setter)))))))
        (when (eq op 'labels) (introduce))
        (unless (eq op 'macrolet)
          (dolist (definition definitions)
            (let* ((spec (parts definition))
                   (*recursive-usage*
                     (and (eq op 'labels)
                          (multiple-value-bind (owner name) (lint-symbol (first spec))
                            (usage-entry owner name t)))))
              (lint-function-tail doc (rest spec) (if (eq op 'labels) inner functions)))))
        (when (or (eq op 'flet) (and *reference-sites* (eq op 'macrolet))) (introduce))
        (lint-body doc (rest args) inner t)))))

(defun lint-operator (site functions)
  (multiple-value-bind (owner name) (lint-symbol site)
    (when (and owner name)
      (let ((types nil))
        (when functions
          (let ((key (cons owner name)))
            (dolist (frame functions)
              (let ((local (gethash key frame)))
                (cond ((and (consp local) (eq (car local) :ftype))
                       (unless types (setf types (cdr local))))
                      (local
                       (read-local-function owner name site)
                       (return-from lint-operator (values nil local types))))))))
        (multiple-value-bind (op signature global-types missing) (lint-global owner name)
          (values op (or signature (and types :function)) (or types global-types) owner name
                  (and missing (not types))))))))

(defun missing-function (site owner name)
  (when (and (not (potential-number-p (atom-text site))) (lint-name-visible-p owner name))
    (lint-finding site "undefined-function"
      (format nil "No function or macro named ~A is visible." (atom-text site)))
    t))

(defun lint-function-literal (doc node functions)
  ;; #'NAME and #'(SETF NAME) are references. A lambda expression also
  ;; contains executable forms.
  (let* ((items (lint-list-items node)) (head (first items)))
    (cond ((atom-text node)
           (when *reference-sites* (reference-function node :read))
           (multiple-value-bind (op signature types owner name missing) (lint-operator node functions)
             (declare (ignore op types))
             (when missing (missing-function node owner name))
             (unless (or owner signature) (uncertain-usage))))
          ((and *reference-sites* (setter-site node))
           (reference-function (setter-site node) :read :setter))
          ((and (atom-text head) (eq (lint-operator head functions) 'lambda))
           (lint-function-tail doc (cdr items) functions))
          (t (uncertain-usage)))))

(defun lint-structured-form (doc op args functions head)
  ;; Standard operator identity has already been checked. LET, LET* and
  ;; SYMBOL-MACROLET affect only the value namespace. A symbol macro's
  ;; expansion can refer to a different lexical environment at each use.
  (lint-structure doc op args head)
  (when (member op '(defun defmacro defgeneric define-compiler-macro))
    (let* ((site (first args))
           (text (atom-text site))
           (name (and text (observed-value (list* :standard-definition *lint-package* text)))))
      (when name
        (lint-finding site "standard-function-redefinition"
          (format nil "This defines CL:~A. Use a distinct symbol or shadow the name in your package." name)
          :severity 1))))
  (case op
    ((quote) nil)
    ((defpackage) (lint-package-definition doc args head))
    ((defstruct defclass define-condition)
     (uncertain-usage)
     (when *reference-sites* (reference-superclasses op args))
     (lint-class-definition doc op args head))
    ((flet labels macrolet) (lint-local-functions doc op args functions))
    ((function) (lint-function-literal doc (first args) functions))
    ((formatter) (when (null (rest args)) (format-control (first args) nil)))
    ((lambda) (lint-function-tail doc args functions))
    ((defun) (lint-function-tail doc (cdr args) functions))
    ((defmacro define-compiler-macro deftype)
     (let ((*check-free-variables* nil) (*uses* *uses*))
       (when *reference-sites* (reference-parameters doc (second args) functions))
       (lint-body doc (cddr args) functions)))
    ((defmethod)
     (uncertain-usage)
     (let ((tail (method-lambda-tail (cdr args))) (*check-free-variables* nil) (*uses* *uses*))
       (when *reference-sites* (reference-parameters doc (first tail) functions t))
       (lint-body doc (cdr tail) functions)))
    ((let let* multiple-value-bind) (lint-value-bindings doc op args functions))
    ((do do*)
     (uncertain-usage)
     (let ((*variable-types* nil) (*check-free-variables* nil) (*uses* *uses*))
       (dolist (binding (lint-list-items (first args)))
         (let ((items (lint-list-items binding)))
           (if *reference-sites*
               (progn
                 (when (second items) (lint-form doc (second items) functions))
                 (when (eq op 'do*) (bind-usage (or (first items) binding))))
               (lint-expressions doc (rest items) functions))))
       (when *reference-sites*
         (when (eq op 'do) (reference-bindings (first args)))
         (dolist (binding (lint-list-items (first args)))
           (lint-expressions doc (cddr (lint-list-items binding)) functions)))
       (let ((body (rest args)))
         (lint-expressions doc (lint-list-items (pop body)) functions)
         (lint-body doc body functions))))
    ((dolist dotimes with-open-file with-open-stream)
     (uncertain-usage)
     (let* ((*variable-types* nil) (spec (lint-list-items (first args)))
            (iteration (member op '(dolist dotimes))))
       (when (second spec) (lint-form doc (second spec) functions))
       (unless iteration (lint-expressions doc (cddr spec) functions))
       (let ((*check-free-variables* nil) (*uses* *uses*))
         (when (and *reference-sites* spec) (bind-usage (first spec)))
         (when iteration (lint-expressions doc (cddr spec) functions))
         (lint-body doc (rest args) functions))))
    ((setq psetq setf psetf)
     ;; A place has its own expansion protocol. Its accessor need not
     ;; even be callable with these arguments.
     (loop for tail on args by #'cddr while (cdr tail) do
       (unless (atom-text (first tail)) (uncertain-usage))
       (when *reference-sites* (reference-place doc (first tail) functions))
       (lint-form doc (second tail) functions)))
    ((incf decf pop push pushnew)
     (uncertain-usage)
     (when *reference-sites*
       (when (and (member op '(push pushnew)) args) (lint-form doc (pop args) functions))
       (when args (reference-place doc (pop args) functions))
       (lint-expressions doc args functions)))
    ((case ecase typecase etypecase ccase ctypecase)
     (if (member op '(ccase ctypecase)) (uncertain-usage)
         (when args (lint-form doc (first args) functions)))
     (dolist (clause (cdr args))
       (when (and *reference-sites* (member op '(typecase etypecase ctypecase)))
         (reference-class (first (lint-list-items clause))))
       (lint-expressions doc (rest (lint-list-items clause)) functions)))
    ((cond)
     (dolist (clause args) (lint-expressions doc (lint-list-items clause) functions)))
    ((loop) (uncertain-usage)
     (let ((*variable-types* nil) (*check-free-variables* nil))
       (if *reference-sites* (reference-loop doc args functions)
           (lint-expressions doc (lint-loop doc args) functions))))
    ((locally) (let ((*usage-outer* *uses*)) (lint-body doc args functions t)))
    ((symbol-macrolet) (uncertain-usage)
     (let ((*uses* (and *reference-sites* *uses*)) (*check-free-variables* nil))
       (when *reference-sites* (reference-bindings (first args)))
       (lint-body doc (rest args) functions)))
    ((with-slots with-accessors)
     (when (second args) (lint-form doc (second args) functions))
     (uncertain-usage)
     (let ((*uses* (and *reference-sites* *uses*)) (*check-free-variables* nil))
       (when *reference-sites* (reference-bindings (first args)))
       (lint-body doc (cddr args) functions)))
    ((destructuring-bind)
     (uncertain-usage)
     (when (second args) (lint-form doc (second args) functions))
     (let ((*check-free-variables* nil) (*uses* *uses*))
       (when *reference-sites* (reference-parameters doc (first args) functions))
       (lint-body doc (cddr args) functions)))
    ((block return-from eval-when multiple-value-setq)
     (when (and *reference-sites* (eq op 'multiple-value-setq))
       (dolist (site (lint-list-items (first args))) (reference-variable site :write)))
     (lint-expressions doc (rest args) functions))
    ((defvar defparameter defconstant)
     (when (second args) (lint-form doc (second args) functions)))
    ((tagbody) (dolist (arg args) (when (eq :list (node-kind arg)) (lint-form doc arg functions))))
    ((progv)
     (let ((*check-free-variables* nil)) (lint-expressions doc args functions)))
    ((if when unless and or progn prog1 prog2 return
      catch throw unwind-protect ignore-errors time multiple-value-call
      multiple-value-prog1 multiple-value-list nth-value)
     (lint-expressions doc args functions))
    (otherwise (uncertain-usage))))

(defun lint-form (doc form &optional functions top-level-p)
  (case (node-kind form)
    (:atom (read-variable form))
    (:quoted (when (char= (char (document-text doc) (node-start form)) #\`) (uncertain-usage)))
    ((:opaque :prefix) (uncertain-usage))
    (:function (lint-function-literal doc (first (parts form)) functions) 'function)
    (:list
     (let* ((items (parts form)) (head (first items)) (args (cdr items)))
       (when (null items) (return-from lint-form 'null))
       (when (eq (node-kind head) :list)
         (return-from lint-form (lint-lambda-call doc head args functions)))
       (unless (and (atom-text head) (not (lint-uncertain-p args)))
         (return-from lint-form (uncertain-usage)))
       (when *reference-sites* (reference-function head :call))
       (multiple-value-bind (op signature types owner name missing) (lint-operator head functions)
           (when *reference-sites* (reference-designators doc op args))
           (when (equal owner "MIRICL-JS")
             (lint-project-call doc owner name args top-level-p))
           (cond ((or (consp signature) (eq signature :function))
                  (if (and (consp signature) (lint-arity head signature (length args)))
                      (lint-expressions doc args functions)
                      (lint-call doc head op signature args functions types)))
                 ((eq op 'the)
                  (lint-structure doc op args head)
                  (when (and (second args) (null (cddr args)))
                    (lint-form doc (second args) functions)
                    (source-type (first args))))
                 (op (lint-structured-form doc op args functions head) nil)
                 (t
                  ;; A missing definition might eventually turn out to
                  ;; be a macro. Check direct value names, but never
                  ;; interpret nested syntax or infer unused bindings.
                  (when (and missing (missing-function head owner name))
                    (dolist (arg args)
                      (when (atom-text arg) (check-variable-reference arg))))
                  (uncertain-usage))))))))
