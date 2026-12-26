;;;; Ordinary calls, including a known function passed to FUNCALL or APPLY.
;;;; Keep signatures detached from syntax and live objects so an EQUAL
;;;; comparison also notices changes to accepted keyword arguments.
(in-package #:miricl-lsp)

;; A range (min . max) with no upper bound may carry (:KEYS position . names)
;; instead of NIL. :OPEN-KEYS allows extensions. Names in KEYWORD are strings.
;; An explicit name can be a symbol from any package (CLHS 3.4.1.4).
(defun keyword-identity (owner name)
  (when (and owner name)
    (if (equal owner "KEYWORD") name (cons owner name))))

(defun parameter-keyword (item kind source)
  ;; The grammar has already validated each group and (name variable)
  ;; pair. For an implicit name only the variable's spelling matters.
  (let* ((var (if (eq kind :group) (first (if source (parts item) item)) item))
         (pair (if source (parts var) (when (consp var) var)))
         (key (if pair (first pair) var)))
    (cond (source
           (unless (decimal-constant (atom-text key))
             (multiple-value-bind (owner name) (lint-symbol key)
               (if pair (keyword-identity owner name) name))))
          ((<= (length (symbol-name key)) 1024)
           (let ((name (symbol-name key)) (package (symbol-package key)))
             (if pair (keyword-identity (and package (package-name package)) name) name))))))

(defun standard-arity (symbol range)
  ;; Reuse the target's positional argument contracts (including optional
  ;; arguments). Leave extension keywords, generic dispatch, and empty
  ;; ANSI &KEY sections open. COMPILE-FILE itself accepts :BLOCK-COMPILE.
  (flet ((property (key) (miricl-compiler::standard-function-property symbol key)))
    (let ((keys (and range (null (cdr range)) (property :keywords))))
      (if (and keys (not (eq (property :kind) :generic-function)))
          (list* (car range)
                 (if (or (property :allow-other-keys)
                         (member symbol '(compile-file load open make-package make-hash-table
                                          ensure-generic-function)))
                     :open-keys :keys)
                 (length (property :argument-types))
                 (mapcar #'symbol-name keys))
          range))))

(defun call-quoted-value (doc node functions)
  (case (node-kind node)
    (:datum (first (parts node)))
    (:quoted (quoted-literal doc node))
    (:list
     (let ((items (parts node)))
       (when (and (second items) (null (cddr items))
                  (eq (lint-operator (first items) functions) 'quote))
         (second items))))))

(defun call-keyword (doc node functions)
  ;; A computed name might itself be :ALLOW-OTHER-KEYS. Do not equate
  ;; an unquoted variable's name with its value.
  (let* ((literal (call-quoted-value doc node functions)) (value (or literal node)))
    (case (node-kind value)
      (:atom
       (if (decimal-constant (node-text value)) :invalid
           (multiple-value-bind (owner name) (lint-symbol value)
             (when (or literal (equal owner "KEYWORD")
                       (and (equal owner "COMMON-LISP") (member name '("T" "NIL") :test #'equal)))
               (keyword-identity owner name)))))
      (:list (cond ((null (parts value)) '("COMMON-LISP" . "NIL"))
                   (literal :invalid)))
      ((:string :vector :function) :invalid)
      (:opaque (when (eq 'character (literal-type doc value)) :invalid)))))

(defun lint-keywords (doc head signature args functions)
  ;; CLHS 3.4.1.4.1 and 3.5.1.4–6. Defer findings until the leftmost
  ;; :ALLOW-OTHER-KEYS has been accounted for, even after a bad pair.
  (let ((names (cdddr signature)) (seen nil) (bad nil) (invalid nil))
    (loop for pairs on (nthcdr (third signature) args) by #'cddr
          for key = (first pairs) for value = (second pairs) do
      (unless value
        (lint-finding key "odd-keyword-arguments"
          (format nil "~A requires a value after this keyword argument." (atom-text head)))
        (return-from lint-keywords t))
      (let ((name (call-keyword doc key functions)))
        (cond ((or (not name) (equal name "ALLOW-OTHER-KEYS"))
               (unless seen
                 (unless (lint-empty-list-p (or (call-quoted-value doc value functions) value))
                   (return-from lint-keywords nil))
                 (when name (setf seen t))))
              ((and (not bad) (not (member name names :test #'equal)))
               (setf bad key invalid (eq name :invalid))))))
    (when bad
      (if invalid
          (lint-finding bad "invalid-keyword" "A keyword argument name must be a symbol.")
          (lint-finding bad "unknown-keyword"
            (format nil "~A does not accept this keyword argument." (atom-text head))))
      t)))

(defun call-datum-type (doc node)
  ;; An element of a quoted APPLY tail is data even if it happens to be
  ;; a well-formed call or the name of a variable with a type declaration.
  (case (node-kind node)
    (:atom
     (let* ((text (node-text node)) (n (decimal-constant text)))
       (cond (n (list 'integer n n))
             ((lint-empty-list-p node) 'null)
             ((eql 0 (position #\: text)) 'keyword)
             ((alpha-char-p (char text 0)) 'symbol))))
    (:list (if (parts node) 'cons 'null))
    (:function 'cons)
    (:quoted (when (quoted-literal doc node) 'cons))))

(defun apply-datum (node)
  ;; Preserve the range of each literal for type and keyword diagnostics.
  ;; Strings remain usable as FORMAT control strings.
  (if (member (node-kind node) '(:string :vector :opaque)) node
      (make-node :kind :datum :children (list node) :region (node-region node)
                 :begin (node-begin node) :finish (node-finish node))))

(defun spread-arguments (doc args functions)
  (unless args (return-from spread-arguments nil))
  (let* ((last (car (last args))) (quoted (call-quoted-value doc last functions))
         (items (lint-list-items (or quoted last))))
    (cond ((lint-empty-list-p (or quoted last)) (values (butlast args) t))
          ((and quoted items)
           (values (append (butlast args) (mapcar #'apply-datum items)) t))
          ((and items (eq (lint-operator (first items) functions) 'list))
           (values (append (butlast args) (cdr items)) t)))))

(defun call-target (doc node functions)
  ;; FUNCTION looks up names lexically. A quoted symbol designates the
  ;; global function even inside a FLET binding the same name.
  (let* ((quoted (call-quoted-value doc node functions))
         (items (lint-list-items node))
         (target (cond ((atom-text quoted) quoted)
                       (quoted nil)
                       ((eq (node-kind node) :function) (first (parts node)))
                       (items
                        (case (lint-operator (first items) functions)
                          (function (unless (cddr items) (second items)))
                          (lambda node))))))
    (cond ((atom-text target)
           (multiple-value-bind (op signature types) (lint-operator target (unless quoted functions))
             (when (or (consp signature) (eq signature :function))
               (values target op signature types (when quoted :global)))))
          (target
           (let ((lambda-list (lint-list-items target)))
             (when (and lambda-list (eq (lint-operator (first lambda-list) functions) 'lambda))
               (let ((signature (lint-parameters (second lambda-list))))
                 (when signature
                   (values (first lambda-list) nil signature nil (second lambda-list))))))))))

(defun lint-known-arguments (doc head op signature args functions types)
  (when (eq op 'format) (format-control (second args) (length (cddr args))))
  (cond ((and (consp signature) (consp (cdr signature)) (eq (second signature) :keys)
              (lint-keywords doc head signature args functions))
         (lint-expressions doc args functions))
        (types (lint-arguments doc head op args functions types))
        (t (lint-expressions doc args functions))))

(defun lint-lambda-call (doc head args functions)
  (let* ((items (lint-list-items head))
         (signature (and items (not (lint-uncertain-p args))
                         (eq (lint-operator (first items) functions) 'lambda)
                         (lint-parameters (second items)))))
    (unless signature (return-from lint-lambda-call (uncertain-usage)))
    (lint-function-tail doc (rest items) functions)
    (if (and (consp signature) (lint-arity (first items) signature (length args)))
        (lint-expressions doc args functions)
        (lint-known-arguments doc (first items) nil signature args functions nil))))

(defun lint-call (doc head op signature args functions types)
  ;; Forward just one layer, so a long flat chain of #'FUNCALL cannot
  ;; turn into unbounded recursion. Traverse each evaluated operand once.
  (when (and args (member op '(funcall apply)))
    (multiple-value-bind (target operator range contract) (call-target doc (first args) functions)
      (when target
        (multiple-value-bind (actual known)
            (if (eq op 'funcall) (values (cdr args) t) (spread-arguments doc (cdr args) functions))
          (when known
            (lint-expressions doc (list (first args)) functions)
            (return-from lint-call
              (if (and (consp range) (lint-arity target range (length actual)))
                  (lint-expressions doc actual functions)
                  (lint-known-arguments doc target operator range actual functions contract))))))))
  (lint-known-arguments doc head op signature args functions types))
