;;;; Read-only views of the guest obarray and the synchronized source index.
;;;; Neither completion nor diagnostics may resolve an autoload or expand
;;;; a user macro. Calls and value references occupy different namespaces.
(in-package #+mirimacs-elisp-lsp #:miriel-lsp #-mirimacs-elisp-lsp #:miricl-lsp)

(defparameter *server-name* "miriel")
(defun completion-triggers () (js:array "-" ":"))

(defun special-arguments (operator)
  (let ((names (case operator
                 ((:defun :defmacro :defsubst) '("name" "args" "&rest" "body"))
                 (:defvar '("symbol" "&optional" "initvalue" "docstring"))
                 (:defconst '("symbol" "initvalue" "&optional" "docstring"))
                 (:lambda '("args" "&rest" "body"))
                 (:if '("cond" "then" "&rest" "else"))
                 (:while '("test" "&rest" "body"))
                 ((:let :let*) '("bindings" "&rest" "body"))
                 (:setq '("&rest" "pairs"))
                 ((:quote :function) '("arg"))
                 (:catch '("tag" "&rest" "body"))
                 (:unwind-protect '("body" "&rest" "cleanup"))
                 ((:condition-case :condition-case-unless-debug) '("var" "body" "&rest" "handlers"))
                 (:prog1 '("first" "&rest" "body"))
                 (:prog2 '("first" "second" "&rest" "body"))
                 (t '("&rest" "forms")))))
    (parameters names)))

(defun installed-documentation (sym)
  ;; In the editor, documentation-property can evaluate a Lisp form
  ;; and documentation can run key substitution hooks. The dispatcher
  ;; only reads literal metadata and the image's verified DOC offsets.
  (multiple-value-bind (fn owner) (miriel::el-indirect sym)
    (let ((property (miriel::el-get sym (find-symbol "function-documentation" :miriel-symbols))))
      (miriel::el-document-text
       (or (and (or (stringp property) (integerp property)) property)
           (gethash sym miriel::*el-documents*) (gethash fn miriel::*el-documents*)
           (and owner (gethash owner miriel::*el-documents*))
           (getf (miriel::el-lambda-info fn) :doc))
       t))))

(defun live-binding (session key &optional (documentation t))
  (let* ((space (car key)) (name (cdr key)) (sym (find-symbol name :miriel-symbols))
         (info (gethash key miriel::*el-definitions*)))
    (when sym
      (if (eq space :function)
          (let ((special (gethash sym miriel::*el-operators*))
                (fn (miriel::el-symbol-function sym)))
            (cond (special (make-binding :name name :owner space :kind :special
                                         :params (special-arguments special)))
                  (fn
                   (multiple-value-bind (args known) (miriel::el-arglist sym)
                     (make-binding :name name :owner space
                                   :kind (if (and (consp fn)
                                                  (eq (car fn) (find-symbol "macro" :miriel-symbols)))
                                             :macro :function)
                                   :params (when (and known (ignore-errors (list-length args))
                                                      (every #'symbolp args))
                                             (parameters (mapcar #'miriel::el-symbol-name args)))
                                   :doc (let ((doc (if (session-open-buffers-only session)
                                                       (and documentation (installed-documentation sym))
                                                       (miriel::el-documentation sym))))
                                          (when (stringp doc) doc)))))))
          (when (and (eq space :variable)
                     (or (miriel::el-default-boundp sym) (miriel::el-special-p sym)))
            (make-binding :name name :owner space :kind :variable
                          :doc (when (stringp (getf info :doc)) (getf info :doc))))))))

(defun primary-definition (matches)
  ;; A generic and its methods describe one callable. Prefer the
  ;; generic's signature and documentation, but retain all locations.
  (cond ((null (cdr matches)) (first matches))
        ((every (lambda (item) (member (binding-kind item) '(:generic :method))) matches)
         (or (find :generic matches :key #'binding-kind) (first matches)))))

(defun resolve-binding (session index key &optional (documentation t))
  (if (binding-p key) key
      (let ((matches (gethash key index)))
        (cond (matches (primary-definition matches))
              ((eq (car key) :type)
               (find :class (gethash (cons :function (cdr key)) index) :key #'binding-kind))
              (t (live-binding session key documentation))))))

(defun definition-source (session item)
  (let* ((key (binding-key item)) (info (gethash key miriel::*el-definitions*))
         (source (getf info :file))
         (doc (and source (verified-source-document session source))))
    (when doc
      (find key (document-definitions doc) :test #'equal :key #'binding-key))))

(defun signature-label (binding)
  (let* ((name (binding-name binding)) (args (binding-params binding)))
    (if args (format nil "(~A~{ ~A~})" name (arguments-names args)) name)))

(defun opaque-macro-p (item)
  ;; Only diagnose arguments whose evaluation or binding syntax we know.
  ;; In particular, names in a cl-loop or a user macro may be literal
  ;; keywords or new bindings. Expanding it would execute untrusted code.
  (and (eq (binding-kind item) :macro)
       (not (member (binding-name item)
                    '("when" "unless" "ignore-errors" "dolist" "dotimes"
                      "cl-flet" "cl-labels" "js-invoke")
                    :test #'equal))))

(defun diagnostics (session doc)
  (analyze-document doc)
  (let ((out (js:array)) (used (make-hash-table)) (opaque-end 0)
        (index (ensure-index session))
        (lexical (miriel:source-lexical-p (document-text doc) (equal (document-uri doc) "file:///repl.el"))))
    (labels
        ((report (range level code message)
           (js:invoke out "push"
                      (js:object "range" range "severity" level "source" *server-name*
                                 "code" code "message" message)))
         (issue (node level code template &rest args)
           (report (source-range session doc node) level code (apply #'format nil template args)))
         (check-call (node call item)
           (let* ((args (binding-params item)) (argc (length (cdr (parts call)))))
             (when (and args (not (node-incomplete call))
                        (or (< argc (arguments-minimum args))
                            (and (arguments-maximum args) (> argc (arguments-maximum args)))))
               (issue node 1 "invalid-arity" "Wrong number of arguments for ~A. Received ~D."
                      (signature-label item) argc)))))
      (cond
        ((document-problems doc)
         (loop for (start end message severity) in (document-problems doc) do
           (report (span session doc start end) severity "syntax" message)))
        (t
         (dolist (site (document-references doc))
           (checkpoint)
           (let* ((node (occurrence-node site)) (key (occurrence-key site))
                  (opaque (< (node-start node) opaque-end))
                  (declaration (eq (occurrence-role site) :declaration)))
             (when (and (binding-p key) (or opaque (not declaration))) (setf (gethash key used) t))
             (unless (or opaque declaration)
               (let ((item (resolve-binding session index key nil)) (call (occurrence-call site)))
                 (cond
                   ((and call item)
                    (check-call node call item)
                    (when (opaque-macro-p item) (setf opaque-end (node-end call))))
                   ((or item (gethash key index)))
                   (call (issue node 2 "unknown-function" "Unknown function ~A." (atom-text node)))
                   ((and lexical (eq (car key) :variable) (eq (occurrence-role site) :read))
                    (issue node 2 "free-variable" "Reference to free variable ~A." (atom-text node))))))))
         (when lexical
           (dolist (local (document-contexts doc))
             (let* ((name (binding-name local)) (sym (find-symbol name :miriel-symbols)))
               (unless (or (gethash local used) (not (eq (binding-owner local) :variable))
                           (zerop (length name)) (char= (char name 0) #\_)
                           (and sym (miriel::el-special-p sym))
                           (gethash (cons :variable name) index))
                 (issue (binding-site local) 2 "unused-variable" "Unused lexical variable ~A." name)))))))
      (setf (document-lint doc) (session-indexed session))
      out)))

(defun location (session item)
  (let ((doc (binding-document item)))
    (js:object "uri" (document-uri doc) "range" (source-range session doc (binding-site item)))))

(defun map-sources (session fn)
  (dolist (table (list (session-documents session) (session-sources session)))
    (loop for doc being the hash-values of table when (document-text doc) do
      (checkpoint) (funcall fn doc))))

(defun symbols (session doc &optional query)
  (let ((out (js:array)))
    (flet ((collect-from (source)
             (dolist (item (document-definitions source))
               (let ((name (binding-name item)))
                 (when (and (not (eq (binding-kind item) :implicit))
                            (or (not query) (search query name :test #'char-equal)))
                   (let ((entry (js:object "name" name "kind"
                                           (case (binding-kind item)
                                             ((:function :macro :generic) 12) ((:type :class) 5) (:method 6)
                                             (:structure 23)
                                             (:field 8) (:constant 14) (t 13)))))
                     (if (and doc (session-hierarchy session))
                         (progn
                           (js:define-data-property entry "range" (source-range session doc (binding-form item)))
                           (js:define-data-property entry "selectionRange" (source-range session doc (binding-site item))))
                         (js:define-data-property entry "location" (location session item)))
                     (js:invoke out "push" entry)))))))
      (if doc (collect-from doc) (map-sources session #'collect-from)))
    out))

(defun key-at (doc node)
  (let ((site (find node (document-references doc) :key #'occurrence-node)))
    (and site (occurrence-key site))))

(defun references (session doc key params highlight)
  (let ((declarations (or highlight (field (field params "context") "includeDeclaration")))
        (out (js:array)))
    (unless (member declarations '(nil t)) (invalid))
    (flet ((emit (source)
             (dolist (site (document-references source))
               (checkpoint)
               (let ((role (occurrence-role site)))
                 (when (and (equal key (occurrence-key site)) (or declarations (not (eq role :declaration))))
                   (let ((range (source-range session source (occurrence-node site))))
                     (js:invoke out "push"
                                (if highlight (js:object "range" range "kind" (if (eq role :read) 2 3))
                                    (js:object "uri" (document-uri source) "range" range)))))))))
      (when key
        (if (or highlight (binding-p key)) (emit doc) (map-sources session #'emit))))
    out))

(defun completions (session doc point path index)
  (let* ((node (first path)) (token (atom-text node))
         (start (if token (node-start node) point)) (end (if token (node-end node) point))
         (prefix (symbol-spelling (document-text doc) start point))
         (range (span session doc start end)) (seen (make-hash-table :test 'equal))
         (items (js:array)) (key (key-at doc node))
         (slot (and (consp key) (eq (car key) :slot)))
         (type (and (consp key) (eq (car key) :type)))
         (call (or (and (consp key) (eq (car key) :function))
                   (and (binding-p key) (eq (binding-owner key) :function))
                   (and node (eq (node-kind node) :list) (not (parts node))))))
    (labels ((offer (name kind &optional binding)
               (when (and (miriel::el-completion-prefix-p prefix name) (not (gethash name seen))
                          (not (find-if #'miriel::el-terminator-p name))
                          (eq slot (eq kind :field))
                          (or (not type) (member kind '(:class :type :structure)))
                          (or (not call) (and binding (eq (binding-owner binding) :function))))
                 (setf (gethash name seen) t)
                 (let ((entry (js:object "label" name "kind"
                                         (case kind ((:function :generic :implicit) 3)
                                           ((:class :type) 7) (:structure 22) (:method 2) (:field 5)
                                           ((:macro :special) 14) (:constant 21) (t 6))
                                         "textEdit" (js:object "range" range "newText" name))))
                   (when binding
                     (when (binding-doc binding) (js:define-data-property entry "documentation" (binding-doc binding)))
                     (when (binding-params binding) (js:define-data-property entry "detail" (signature-label binding))))
                   (js:invoke items "push" entry))))
             (candidate (item) (offer (binding-name item) (binding-kind item) item)))
      (unless call (offer "nil" :constant) (offer "t" :constant))
      (dolist (item (document-contexts doc))
        (let ((scope (binding-context item)))
          (when (<= (car scope) point (cdr scope)) (candidate item))))
      (loop for definitions being the hash-values of index do
        (checkpoint) (candidate (or (primary-definition definitions) (first definitions))))
      (unless (or slot type)
        (miriel::el-map-completion-symbols
         prefix (lambda (name symbol)
                  (declare (ignore symbol))
                  (checkpoint)
                  (let ((item (or (live-binding session (cons :function name))
                                  (unless call (live-binding session (cons :variable name))))))
                    (when item (candidate item)))))))
    (js:object "isIncomplete" nil "items" items)))

(defun signature-help (session doc point path index)
  (let* ((form (find :list path :key #'node-kind))
         (head (first (parts form))) (key (key-at doc head))
         (item (and key (resolve-binding session index key))) (args (and item (binding-params item))))
    (if args
        (let* ((entry (js:object "label" (signature-label item))) (params (js:array)) (count 0)
               (active (loop for node in (cdr (parts form)) count (< (node-end node) point))))
          (when (binding-doc item) (js:define-data-property entry "documentation" (binding-doc item)))
          (loop for arg in (arguments-names args) unless (miriel::el-completion-prefix-p "&" arg) do
            (incf count)
            (js:invoke params "push" (js:object "label" arg)))
          (js:define-data-property entry "parameters" params)
          ;; All arguments after the optional ones belong to one rest slot.
          (js:object "signatures" (js:array entry) "activeSignature" 0
                     "activeParameter" (min active (max 0 (1- count)))))
        js:+null+)))

(defun js-source (session path)
  (let* ((node (first path)) (form (second path)) (op (operator-name form))
         (receiver (second (parts form))))
    (cond
      ((and (equal op "js-module") (eq node receiver))
       (module-definition session (literal-text node) nil nil))
      ((and (member op '("js-get" "js-invoke") :test #'equal)
            (eq node (third (parts form))) (equal (operator-name receiver) "js-module"))
       (module-definition session (literal-text (second (parts receiver))) nil (literal-text node)))
      (t js:+null+))))

(defun definition-or-hover (session doc node key index hover)
  (let ((item (and key (resolve-binding session index key hover))))
    (cond
      ((not item) js:+null+)
      (hover
       (let ((text (format nil "~A~%~(~A~)~@[~%~%~A~]"
                           (signature-label item) (binding-kind item) (binding-doc item))))
         (js:object "range" (source-range session doc node)
                    "contents" (js:object "kind" "plaintext" "value" text))))
      ((member (binding-kind item) '(:generic :method))
       (let ((out (js:array (location session item))))
         (dolist (definition (reverse (gethash key index)) out)
           (unless (eq item definition) (js:invoke out "push" (location session definition))))))
      (t
       (let ((definition (if (binding-site item) item (definition-source session item))))
         (if definition (js:array (location session definition)) js:+null+))))))

(defun query (session method params)
  (when (equal method "workspace/symbol")
    (ensure-index session)
    (return-from query (symbols session nil (text-field params "query"))))
  (unless (or (formatting-method-p method)
              (member method '("textDocument/documentSymbol" "textDocument/diagnostic"
                               "textDocument/foldingRange" "textDocument/selectionRange"
                               "textDocument/completion" "textDocument/hover"
                               "textDocument/references" "textDocument/documentHighlight"
                               "textDocument/definition" "textDocument/signatureHelp") :test #'equal))
    (fail -32601 "Method not found"))
  (let ((doc (gethash (document-uri-of params) (session-documents session))))
    (unless (and doc (document-version doc) (document-text doc))
      (fail -32801 "Expected a synchronized document"))
    (analyze-document doc)
    (cond
      ((formatting-method-p method) (indent-document session doc method params))
      ((equal method "textDocument/foldingRange") (folding-ranges session doc))
      ((equal method "textDocument/selectionRange") (selection-ranges session doc params))
      ((equal method "textDocument/documentSymbol") (symbols session doc))
      ((equal method "textDocument/diagnostic")
       (js:object "kind" "full" "items" (diagnostics session doc)))
      (t
       (let* ((index (ensure-index session)) (point (offset session doc (field params "position")))
              (path (path-at doc point)) (at (first path))
              ;; A quoted symbol can be a recorded function or class
              ;; designator. Leave arbitrary quoted data inert.
              (target (when (and at (eq (node-kind at) :quoted))
                        (or (first (parts at)) (second (parts (second path))))))
              (node (if (and target (<= (node-start target) point (node-end target))
                             (key-at doc target)) target at))
              (key (key-at doc node)))
         (cond
           ((member method '("textDocument/references" "textDocument/documentHighlight") :test #'equal)
            (references session doc key params (equal method "textDocument/documentHighlight")))
           ((and node (eq (node-kind node) :string) (equal method "textDocument/definition"))
            (js-source session path))
           ((and node (member (node-kind node) '(:comment :quoted))) js:+null+)
           ((equal method "textDocument/signatureHelp") (signature-help session doc point path index))
           ((and node (member (node-kind node) '(:opaque :string))) js:+null+)
           ((equal method "textDocument/completion") (completions session doc point (cons node (rest path)) index))
           (t (definition-or-hover session doc node key index (equal method "textDocument/hover")))))))))
