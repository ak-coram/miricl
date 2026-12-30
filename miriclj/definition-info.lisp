;;;; Namespace, Var and special form information shared by editor libraries.
(defpackage #:miriclj.editor
  (:use #:cl)
  (:export #:*special-forms* #:stored-meta-fields #:stored-var-meta
           #:var-display-fields #:registry-vars #:var-kind #:var-visible-p
           #:record-namespace-source #:namespace-source
           #:alias-target #:local-aliases #:local-refers #:map-keywords))
(in-package #:miriclj.editor)

(defvar *special-forms*
  '(("if" "Evaluate one branch according to the test." "test" "then" "else?")
    ("let*" "Bind local names sequentially." "bindings" "exprs*")
    ("letfn*" "Bind mutually recursive functions." "bindings" "exprs*")
    ("loop*" "Establish a recur target with initial bindings." "bindings" "exprs*")
    ("fn*" "Create a function." "name?" "params" "body*")
    ("recur" "Repeat the nearest loop or function with new arguments." "exprs*")
    ("do" "Evaluate expressions in order, returning the last result." "exprs*")
    ("quote" "Return a form as data." "form")
    ("var" "Return the Var for a symbol." "symbol")
    ("def" "Intern a Var in the current namespace." "symbol" "doc?" "init?")
    ("throw" "Raise an exception." "exception")
    ("try" "Run a body with exception handling and cleanup." "exprs*" "clauses*")
    ("catch" "Handle matching exceptions inside try." "type" "name" "exprs*")
    ("handle" "Install a condition handler inside try." "type" "name" "exprs*")
    ("restart" "Offer a named restart inside try." "name" "params" "exprs*")
    ("finally" "Run cleanup on exit from try." "exprs*")
    ("&" "Introduce a rest parameter.")
    ("new" "Construct an instance." "class" "args*")
    ("set!" "Change a thread binding or mutable field." "target" "value")
    ("." "Access a member." "target" "member" "args*")
    ("case*" "Dispatch on a value.")
    ("deftype*" "Define a type.")
    ("reify*" "Construct an implementation of interfaces.")
    ("monitor-enter" "Acquire a monitor." "object")
    ("monitor-exit" "Release a monitor." "object")
    ("clojure.core/import*" "Import a class." "name"))
  "Clojure special form names, help text and argument lists for editor queries.")

(defun stored-meta-fields (meta &optional limit)
  "Collect keyword metadata without calling user lookup methods. Treat opaque or oversized metadata as private."
  ;; Looking up or associating a key in user metadata can invoke a
  ;; comparator or a record's ILookup. Read the stored entries directly.
  ;; Opaque metadata cannot establish that a declaration is public.
  (let ((fields (make-hash-table :test 'equal)))
    (cond ((miriclj::kindp meta :map)
           (let ((iterator (miriclj::unordered-iterator meta)))
             (loop while (funcall iterator :more?) do
               ;; Automatic queries may limit the walk. Never return a
               ;; partial dictionary that could have missed :private.
               (when (and limit (minusp (decf limit)))
                 (clrhash fields)
                 (setf (gethash "private" fields) t)
                 (return))
               (multiple-value-bind (key value) (funcall iterator :get)
                 (when (and (miriclj::named-value-p key) (eq :keyword (miriclj::named-value-kind key)))
                   (let ((text (miriclj::named-value-text key)))
                     (when (and (stringp text) (or (not limit) (<= (length text) 256))
                                (eql (miriclj::named-value-separator key) (miriclj::namespace-separator text)))
                       (setf (gethash text fields) value))))))))
          (meta (setf (gethash "private" fields) t)))
    fields))

(defun stored-var-meta (var &optional limit)
  "Return the stored metadata fields of VAR, optionally inspecting at most LIMIT entries."
  (stored-meta-fields (miriclj::reference-state-meta (miriclj::clj-var-state var)) limit))

(defun var-visible-p (meta owner namespace &key completion private)
  "Test whether a Var in OWNER is visible from NAMESPACE under the requested completion and privacy rules."
  (and (or private (equal namespace owner) (not (miriclj::truthy-p (gethash "private" meta))))
       (not (and completion (miriclj::truthy-p (gethash "completion/hidden" meta))))))

(defun var-display-fields (var)
  "Return metadata for display, including the name, namespace and macro status of VAR."
  ;; Mirror VAR-METADATA's synthetic fields in a fresh dictionary. The
  ;; wire format uses text for both the symbol and its owning namespace.
  (let* ((fields (stored-var-meta var))
         (qualified (miriclj::clj-var-qualified-name var))
         (slash (position #\/ qualified)))
    (setf (gethash "name" fields) (subseq qualified (1+ slash))
          (gethash "ns" fields) (subseq qualified 0 slash))
    (when (miriclj::clj-var-macro-p var) (setf (gethash "macro" fields) t))
    fields))

(defun prefix-p (text prefix)
  (and (<= (length prefix) (length text)) (string= prefix text :end2 (length prefix))))

(defun registry-vars (&optional ns)
  "List registered Vars, optionally restricting the result to namespace NS."
  (let ((prefix (and ns (concatenate 'string ns "/"))))
    (miricl-threads:without-interrupts
      (loop for var being the hash-values of miriclj::*vars*
            when (and (miriclj::clj-var-p var)
                      (or (not prefix) (prefix-p (miriclj::clj-var-qualified-name var) prefix)))
              collect var))))

;; nREPL sees the written ns form even in a file without definitions.
;; Store the path on the namespace itself so a removed and recreated
;; namespace cannot inherit an old editor location.

(defun source-name-p (name)
  (and (stringp name) (plusp (length name)) (char/= #\< (char name 0))))

(defun record-namespace-source (form)
  (let ((source (miriclj::form-file form)) (reader miriclj::*diagnostic-reader*)
        (ns (gethash miriclj::*current-namespace* miriclj::*namespaces*)))
    (when (and ns (equal "ns" (miriclj::operator-name form)) (source-name-p source))
      (setf (miriclj::clj-namespace-source ns)
            (cons source (and reader (miriclj::source-reader-editor-file-p reader)))))))

(defun namespace-source (ns &optional hint (search t))
  "Return the path, the supplying Var if any, and whether the path came from the editor."
  (let* ((owner (gethash ns miriclj::*namespaces*))
         (entry (and owner (miriclj::clj-namespace-source owner))))
    (when entry (return-from namespace-source (values (car entry) nil (cdr entry)))))
  (flet ((try (var)
           (let* ((fields (stored-var-meta var 1024)) (file (gethash "file" fields)))
             (when (source-name-p file)
               (return-from namespace-source
                 (values file var (miriclj::truthy-p (gethash "miriclj/editor-file" fields))))))))
    (when hint (try hint))
    (when search
      (dolist (var (registry-vars ns)) (unless (eq var hint) (try var))))))

(defun var-kind (var meta)
  "Classify VAR for display as a macro, function or ordinary Var."
  (let ((root (miriclj::clj-var-root var)))
    (cond ((miriclj::clj-var-macro-p var) "macro")
          ((or (gethash "arglists" meta) (functionp root) (miriclj::clj-function-p root)) "function")
          (t "var"))))

(defun alias-target (ns alias &optional aliases)
  "Resolve ALIAS in NS, giving local ALIASES precedence over the live registry."
  (or (cdr (assoc alias aliases :test #'equal))
      (gethash (miriclj::qualified-name ns alias) miriclj::*namespace-aliases*)))

(defun local-mappings (ns table)
  (miricl-threads:without-interrupts
    (loop with base = (concatenate 'string ns "/")
          for name being the hash-keys of table
          when (and (prefix-p name base) (stringp (gethash name table)))
            collect (subseq name (length base)))))

(defun local-aliases (ns)
  "List the namespace aliases available in NS."
  (local-mappings ns miriclj::*namespace-aliases*))

(defun local-refers (ns)
  "List names referred into NS from other namespaces."
  (local-mappings ns miriclj::*namespace-refers*))

(defun map-keywords (prefix ns callback &optional aliases)
  "Call CALLBACK with matching keyword spellings, resolving auto-qualified prefixes relative to NS."
  ;; For ::alias/k search the alias target but retain the caller's spelling
  ;; in the completion. Bare ::k searches the current namespace.
  (let* ((auto (prefix-p prefix "::"))
         (slash (and auto (position #\/ prefix)))
         (scope (if slash (alias-target ns (subseq prefix 2 slash) aliases) ns))
         (head (if slash (subseq prefix 0 (1+ slash)) (if auto "::" ":")))
         (tail (subseq prefix (length head)))
         (owner (and auto scope (concatenate 'string scope "/"))))
    (flet ((offer (name)
             (when (prefix-p name tail) (funcall callback (concatenate 'string head name)))))
      (when scope
        (dolist (name (miricl-threads:without-interrupts
                        (loop for k being the hash-keys of miriclj::*keywords*
                              when (stringp k) collect k)))
          (cond ((not auto) (offer name))
                ((prefix-p name owner) (offer (subseq name (length owner)))))))
      (when (and auto (not slash))
        (dolist (alias (append (mapcar #'car aliases) (local-aliases ns)))
          (offer (concatenate 'string alias "/")))))))
