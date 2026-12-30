;;;; Use the target compiler's proof rules for editor diagnostics. A source
;;;; type becomes a small closed tree of standard symbols and integers.
;;;; No calls to the reader, TYPEP, SUBTYPEP, DEFTYPE or SATISFIES.
(in-package #:miricl-lsp)

(defvar *variable-types* nil)
(defvar *standard-calls* (make-hash-table))

(defun standard-call (symbol)
  ;; Descriptors are target contracts, never lambda lists of live functions.
  ;; Share the lookups, including negative results, across all documents.
  (or (gethash symbol *standard-calls*)
      (when (and symbol (fboundp 'miricl-compiler::standard-function-property))
        (flet ((property (key) (miricl-compiler::standard-function-property symbol key)))
          (setf (gethash symbol *standard-calls*)
                (cons (standard-arity symbol (property :arity))
                      (unless (eq (property :kind) :generic-function)
                        (list (property :argument-types) (property :rest-type)
                              (property :result-type)))))))))

(defun standard-token (node)
  (multiple-value-bind (owner name) (lint-symbol node)
    (when (equal owner "COMMON-LISP") (find-symbol name (symbol-package 'cons)))))

(defun decimal-constant (text)
  ;; Bound conversion even for a million-digit token. Other numeric syntax
  ;; remains unknown. The source walk stops at a change of *READ-BASE*.
  (when (and text (<= 1 (length text) 20))
    (let* ((negative (char= (char text 0) #\-))
           (start (if (or negative (char= (char text 0) #\+)) 1 0)) (value 0))
      (when (< start (length text))
        (loop for i from start below (length text) for digit = (- (char-code (char text i)) 48) do
          (unless (<= 0 digit 9) (return-from decimal-constant nil))
          (setf value (+ (* 10 value) digit)))
        (if negative (- value) value)))))

(defun source-type (node)
  (when (and node (fboundp 'miricl-compiler::hir-symbolic-target-type-p))
    (let ((fuel 64))
      (labels ((convert (part depth)
                 (when (or (zerop depth) (minusp (decf fuel))) (return-from source-type nil))
                 (case (node-kind part)
                   (:atom (or (decimal-constant (node-text part)) (standard-token part)
                              (return-from source-type nil)))
                   (:list
                    ;; EQL and MEMBER are literal contexts. Never interpret
                    ;; an unrecognized object as its name or as a type.
                    (when (member (standard-token (first (parts part))) '(eql member))
                      (return-from source-type nil))
                    (loop for child in (parts part) collect (convert child (1- depth))))
                   (t (return-from source-type nil)))))
        (let ((type (convert node 12)))
          (when (miricl-compiler::hir-symbolic-target-type-p type) type))))))

(defun function-types (node)
  ;; A list of positional types, rest type and primary result. No proof
  ;; from the tail of a keyword call, even if a keyword looks literal.
  (let* ((items (lint-list-items node)) (params (second items))
         (mode :required) (positional nil) (rest nil))
    (when (and params (null (cdddr items)) (eq (standard-token (first items)) 'function)
               (or (eq (node-kind params) :list) (eq (standard-token params) '*)))
      (loop for arg in (lint-list-items params) do
        (case (standard-token arg)
          (&optional (unless (eq mode :required) (return-from function-types nil))
                     (setf mode :optional))
          (&rest (unless (member mode '(:required :optional)) (return-from function-types nil))
                 (setf mode :rest))
          (&key (setf rest nil mode :key) (return))
          (otherwise
           (when (eq mode :done) (return-from function-types nil))
           (let ((type (or (source-type arg) t)))
             (if (eq mode :rest) (setf rest type mode :done) (push type positional))))))
      (unless (eq mode :rest)
        (list (nreverse positional) rest (source-type (third items)))))))

(defun declared-signature (owner name range)
  ;; Resolve a proclamation where it was written, including its type
  ;; names. Store only detached data in a caller's dependency summary.
  (let ((claims (source-facts (cons owner name) :ftype)))
    (when (and (first claims) (null (rest claims)) (not (eq range :macro)))
      (destructuring-bind (context form spec target) (first claims)
        (let ((*lint-package* (context-namespace context)))
          (when (and (eq (standard-token (first (parts form))) 'declaim)
                     (eq (standard-token (first (parts spec))) 'ftype)
                     (equal (cons owner name) (resolve-token *lint-package* (atom-text target))))
            (let ((types (function-types (second (parts spec)))))
              (when types (return-from declared-signature (list* :declared (or range :function) types))))))))
    range))

(defun lint-body (doc body functions &optional inherit)
  ;; A declaration applies to this body. Across a binding contour discard
  ;; outer value facts that a variable or a symbol macro could obscure.
  (let ((*variable-types* (and inherit *variable-types*)) (*uses* *uses*) (claims nil))
    (when (and (rest body) (eq (node-kind (first body)) :string)) (pop body))
    (loop while (and (equal (operator-name (car body)) "declare")
                     (eq (standard-token (first (parts (car body)))) 'declare)) do
      (loop for spec in (rest (parts (pop body)))
            for items = (lint-list-items spec)
            for op = (standard-token (first items))
            for type = (case op
                         (ftype (function-types (second items)))
                         (type (source-type (second items)))
                         (otherwise (and op (source-type (first items)))))
            do (when (member op '(ignore ignorable special))
                 (note-usage-declaration op (rest items)))
               (when *reference-sites*
                 (reference-declaration op items))
            when type do
        (loop for site in (if (member op '(ftype type)) (cddr items) (cdr items)) do
          (multiple-value-bind (owner name) (lint-symbol site)
            (when (and owner name)
              (let ((key (cons owner name)))
                (if (eq op 'ftype)
                    (progn
                      (unless claims (setf claims (make-hash-table :test 'equal)))
                      (setf (gethash key claims) (cons :ftype type)))
                    (push (cons key type) *variable-types*))))))))
    (lint-expressions doc body (if claims (cons claims functions) functions))))

(defun literal-type (doc node)
  (case (node-kind node)
    (:datum (call-datum-type doc (first (parts node))))
    (:string 'string)
    (:vector 'vector)
    (:function 'function)
    (:opaque
     (let ((start (node-start node)))
       (when (and (>= (- (node-end node) start) 3)
                  (string= "#\\" (document-text doc) :start2 start :end2 (+ start 2)))
         'character)))
    (:quoted
     (when (and (eql (char (document-text doc) (node-start node)) #\') (parts node))
       (let ((quoted (first (parts node))))
         (case (node-kind quoted)
           (:list (if (parts quoted) 'cons 'null))
           ((:string :vector) (literal-type doc quoted))))))
    (:atom
     (let* ((text (node-text node)) (number (decimal-constant text)))
       (cond (number (list 'integer number number))
             ((eql 0 (position #\: text)) 'keyword)
             ((or *variable-types* (string-equal text "nil") (string-equal text "t"))
              (multiple-value-bind (owner name) (lint-symbol node)
                (cond ((and (equal owner "COMMON-LISP") (equal name "NIL")) 'null)
                      ((and (equal owner "COMMON-LISP") (equal name "T")) 'symbol)
                      (*variable-types* (cdr (assoc (cons owner name) *variable-types* :test #'equal)))))))))))

(defun parameter-label (op index)
  ;; MetaSpec supplies names for the explanation. Its English argument
  ;; descriptions are never used as evidence for a mismatch.
  (when op
    (let ((parameters (miricl-editor-docs:signature op)))
      (when (listp parameters)
        (loop for arg in parameters
              unless (eq arg '&optional) do
                (when (or (not (symbolp arg)) (member arg lambda-list-keywords)) (return nil))
                (when (zerop (decf index)) (return (string-downcase (symbol-name arg)))))))))

(defun incompatible-argument-p (actual expected)
  ;; The compiler note also covers finite integer ranges. Opposing
  ;; endpoints can suffice even for an open range such as UNSIGNED-BYTE.
  (or (miricl-debugger::%incompatible-types actual expected)
      (and (fboundp 'miricl-compiler::hir-integer-interval)
           (multiple-value-bind (low high known) (miricl-compiler::hir-integer-interval actual)
             (when (and known (or low high))
               (multiple-value-bind (min max required) (miricl-compiler::hir-integer-interval expected)
                 (and required (or (and high min (< high min)) (and low max (> low max))))))))))

(defun lint-arguments (doc head op args functions types)
  (let ((positional (first types)) (rest (second types)) (bad nil))
    (loop for arg in args for index from 1
          for expected = (if positional (pop positional) rest)
          for result = (lint-form doc arg functions)
          when (and expected (not (eq expected t)) (not (eq expected '*))
                    (fboundp 'miricl-debugger::%incompatible-types)) do
      (let ((actual (or result (literal-type doc arg))))
        (when (and actual (incompatible-argument-p actual expected))
          (setf bad t)
          (let ((*print-pretty* nil) (*print-level* 5) (*print-length* 8))
            (lint-finding arg "type-mismatch"
              (format nil "Argument ~D~@[ (~A)~] of ~A requires ~S. This expression has type ~S."
                      index (parameter-label op index) (atom-text head) expected actual))))))
    (unless bad (third types))))
