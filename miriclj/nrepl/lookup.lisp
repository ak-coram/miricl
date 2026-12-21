;;;; Resolve names against the application's current registry on every call.
(in-package #:miriclj.nrepl)

(session-option "nrepl.middleware.lookup/*lookup-fn*")
(session-option "nrepl.middleware.completion/*complete-fn*")

(defparameter *special-forms*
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
    ("clojure.core/import*" "Import a class." "name")))

(defun stored-meta-fields (meta)
  ;; Looking up or associating a key in user metadata can invoke a
  ;; comparator or a record's ILookup. Read the stored entries directly.
  ;; Opaque metadata cannot establish that a declaration is public.
  (let ((fields (dict)))
    (cond ((miriclj::kindp meta :map)
           (let ((iterator (miriclj::unordered-iterator meta)))
             (loop while (funcall iterator :more?) do
               (multiple-value-bind (key value) (funcall iterator :get)
                 (when (and (miriclj::named-value-p key) (eq :keyword (miriclj::named-value-kind key)))
                   (let ((text (miriclj::named-value-text key)))
                     (when (eql (miriclj::named-value-separator key) (miriclj::namespace-separator text))
                       (setf (gethash text fields) value))))))))
          (meta (setf (gethash "private" fields) t)))
    fields))

(defun stored-var-meta (var)
  (stored-meta-fields (miriclj::reference-state-meta (miriclj::clj-var-state var))))

(defun var-display-fields (var)
  ;; Mirror VAR-METADATA's synthetic fields in a fresh dictionary. The
  ;; wire format uses text for both the symbol and its owning namespace.
  (let* ((fields (stored-var-meta var))
         (qualified (miriclj::clj-var-qualified-name var))
         (slash (position #\/ qualified)))
    (setf (gethash "name" fields) (subseq qualified (1+ slash))
          (gethash "ns" fields) (subseq qualified 0 slash))
    (when (miriclj::clj-var-macro-p var) (setf (gethash "macro" fields) t))
    fields))

;; Only offer names the reader accepts as one unqualified symbol. CIDER
;; can insert these directly into a namespace declaration.
(defun unqualified-name-p (name)
  (and (stringp name) (miriclj::valid-name-p name) (not (find #\/ name))
       (not (find (char name 0) "#'"))
       (not (member name '("nil" "true" "false") :test #'equal))
       (not (digit-char-p (char name 0)))
       (not (and (> (length name) 1) (find (char name 0) "+-")
                 (digit-char-p (char name 1))))
       (notany (lambda (c) (or (< (char-code c) 32) (miriclj::delimiter-p c))) name)))

(defun add-hints (info meta docs arglists)
  (let ((doc (and docs (gethash "doc" meta)))
        (args (and arglists (gethash "arglists" meta))))
    (when (stringp doc) (setf (gethash "doc" info) doc))
    (when (and args (or (miriclj::kindp args :list) (miriclj::kindp args :vector)))
      (setf (gethash "arglists" info) (miriclj:pr-value args))))
  info)

(defun display-owner (owner)
  (or (gethash owner miriclj::*module-specifiers*) owner))

(defun lookup-info (ns name &optional context)
  (unless (gethash ns miriclj::*namespaces*) (error "No such namespace: ~A" ns))
  (multiple-value-bind (info handled) (context-info name ns context)
    (when handled (return-from lookup-info info)))
  (when (miriclj::special-form-name-p name)
    (let ((entry (assoc name *special-forms* :test #'equal)))
      (return-from lookup-info
        (dict "name" name "ns" "clojure.core" "special-form" "true"
              "forms" (list (cons name (cddr entry))) "doc" (second entry)))))
  (let ((info (module-info ns name)))
    (when info (return-from lookup-info info)))
  (let ((var (miriclj::resolved-var ns nil (miriclj::%name :symbol name))))
    (when var
      (let* ((meta (var-display-fields var))
             (info (dict "name" (gethash "name" meta) "ns" (gethash "ns" meta))))
        ;; Expose only nREPL's display metadata. No reader identities,
        ;; executable annotations, Var roots or compiler internals.
        (dolist (key '("file" "added" "resource"))
          (let ((text (gethash key meta)))
            (when (stringp text) (setf (gethash key info) text))))
        (dolist (key '("line" "column"))
          (let ((n (gethash key meta)))
            (when (typep n '(integer 1 2147483647)) (setf (gethash key info) n))))
        (dolist (key '("macro" "deprecated" "special-form" "protocol"))
          (let ((v (gethash key meta)))
            (cond ((stringp v) (setf (gethash key info) v))
                  ((or (eq v t) (miriclj::clj-var-p v) (miriclj::named-value-p v))
                   (setf (gethash key info) (miriclj:pr-value v))))))
        (add-hints info meta t t)
        (setf (gethash "arglists-str" info) (gethash "arglists" info ""))
        (values info var meta)))))

(defun matches-name (text prefix &optional (separator #\-))
  ;; Match initial segments of dash-separated words as well as a plain
  ;; prefix. For instance, map-i and mapi both match map-indexed.
  (when (zerop (length prefix)) (return-from matches-name t))
  (when (and (plusp (length text)) (char= (char text 0) (char prefix 0)))
    (let ((index 1) (skip nil))
      (loop for i from 1 below (length text) while (< index (length prefix)) do
        (let ((c (char text i)))
          (cond ((char= c separator)
                 (setf skip nil)
                 (when (char= c (char prefix index)) (incf index)))
                ((and (not skip) (char= c (char prefix index))) (incf index))
                (t (setf skip t)))))
      (= index (length prefix)))))

(defun local-aliases (ns)
  (miricl-threads:without-interrupts
    (loop with base = (concatenate 'string ns "/")
          for alias being the hash-keys of miriclj::*namespace-aliases*
          when (starts-with alias base) collect (subseq alias (length base)))))

(defun keyword-candidates (prefix ns)
  ;; For ::alias/k search the live alias target but retain the caller's
  ;; spelling in the completion. Bare ::k searches the current namespace.
  (let* ((auto (starts-with prefix "::"))
         (slash (and auto (position #\/ prefix)))
         (scope (if slash (gethash (miriclj::qualified-name ns (subseq prefix 2 slash))
                                   miriclj::*namespace-aliases*)
                    ns))
         (head (if slash (subseq prefix 0 (1+ slash)) (if auto "::" ":")))
         (tail (subseq prefix (length head)))
         (owner (and auto scope (concatenate 'string scope "/")))
         (results nil))
    (flet ((offer (name)
             (when (starts-with name tail)
               (push (dict "candidate" (concatenate 'string head name) "type" "keyword") results))))
      (when scope
        (dolist (name (miricl-threads:without-interrupts
                        (loop for k being the hash-keys of miriclj::*keywords*
                              when (stringp k) collect k)))
          (cond ((not auto) (offer name))
                ((starts-with name owner) (offer (subseq name (length owner)))))))
      (when (and auto (not slash))
        (dolist (alias (local-aliases ns)) (offer (concatenate 'string alias "/")))))
    results))

(defun visible-var (var name scope ns literal)
  (let* ((qualified (miriclj::clj-var-qualified-name var))
         (owner (subseq qualified 0 (position #\/ qualified))))
    (when (if scope (equal scope owner) (equal (miriclj::resolve-qualified name ns) qualified))
      (let ((meta (stored-var-meta var)))
        (unless (or (miriclj::truthy-p (gethash "completion/hidden" meta))
                    (and (not (or (equal ns owner) (find #\# literal)))
                         (miriclj::truthy-p (gethash "private" meta))))
          (values meta owner))))))

(defun registry-vars (&optional ns)
  (let ((prefix (and ns (concatenate 'string ns "/"))))
    (miricl-threads:without-interrupts
      (loop for var being the hash-values of miriclj::*vars*
            when (and (miriclj::clj-var-p var)
                      (or (not prefix) (starts-with (miriclj::clj-var-qualified-name var) prefix)))
              collect var))))

(defun var-kind (var meta)
  (let ((root (miriclj::clj-var-root var)))
    (cond ((miriclj::clj-var-macro-p var) "macro")
          ((or (gethash "arglists" meta) (functionp root) (miriclj::clj-function-p root)) "function")
          (t "var"))))

(defun module-candidates (ns scope head tail extras)
  (let ((results nil))
    (flet ((offer (name)
             (when (matches-name name tail)
               (let* ((text (concatenate 'string head name))
                      (info (javascript-candidate (module-info ns text) text extras)))
                 (when info (push info results))))))
      (if scope
          (let ((module (gethash scope miriclj::*module-specifiers*)))
            (when module (mapc #'offer (js:members module))))
          (dolist (name (miricl-threads:without-interrupts
                          (loop with base = (concatenate 'string ns "/")
                                for local being the hash-keys of miriclj::*namespace-refers*
                                when (starts-with local base) collect (subseq local (length base)))))
            (offer name))))
    results))

(defun add-local-candidates (locals head tail results)
  (let ((matches (dict)))
    (loop for (name . target) in locals
          when (and (not (eq target :dynamic)) (matches-name name tail))
            do (setf (gethash (concatenate 'string head name) matches) t))
    (when (plusp (hash-table-count matches))
      ;; A local hides referred and global Vars with the same spelling.
      (setf results (delete-if (lambda (item) (gethash (gethash "candidate" item) matches)) results))
      (loop for name being the hash-keys of matches
            do (push (dict "candidate" name "type" "local") results)))
    results))

(defun var-candidates (prefix ns extras &optional context)
  (when (starts-with prefix ":") (return-from var-candidates (keyword-candidates prefix ns)))
  (let* ((locals (multiple-value-bind (results interop scope) (interop-candidates prefix ns context extras)
                   (when interop (return-from var-candidates results))
                   scope))
         (literal (or (find-if (lambda (s) (starts-with prefix s)) '("@@#'" "@#'" "#'" "'" "@")) ""))
         (body (subseq prefix (length literal)))
         (slash (miriclj::namespace-separator body))
         (qualifier (when slash (subseq body 0 slash)))
         (scope (and qualifier
                     (or (gethash (miriclj::qualified-name ns qualifier) miriclj::*namespace-aliases*)
                         qualifier)))
         (tail (if slash (subseq body (1+ slash)) body))
         (head (if slash (subseq prefix 0 (- (length prefix) (length tail))) literal))
         (docs (or (member "docs" extras :test #'equal) (member "doc" extras :test #'equal)))
         (args (member "arglists" extras :test #'equal))
         (results (when (and (zerop (length literal))
                             (plusp (hash-table-count miriclj::*module-specifiers*))
                             (miriclj::javascript-available-p))
                    (module-candidates ns scope head tail extras))))
    (dolist (var (registry-vars))
      (let* ((qualified (miriclj::clj-var-qualified-name var))
             (name (subseq qualified (1+ (position #\/ qualified)))))
        (when (matches-name name tail)
          (multiple-value-bind (meta owner) (visible-var var name scope ns literal)
            (when meta
              (let ((candidate (dict "candidate" (concatenate 'string head name)
                                     "type" (var-kind var meta) "ns" owner)))
                (push (add-hints candidate meta docs args) results)))))))
    (unless (or slash (plusp (length literal)))
      (dolist (entry *special-forms*)
        (when (and (miriclj::special-form-name-p (car entry)) (matches-name (car entry) tail))
          (push (dict "candidate" (car entry) "type" "special-form") results)))
      (dolist (value '("nil" "true" "false"))
        (when (starts-with value tail)
          (push (dict "candidate" value "type" "special-form") results)))
      (miricl-threads:without-interrupts
        (loop for name being the hash-keys of miriclj::*namespaces* do
          (when (matches-name name tail #\.) (push (dict "candidate" name "type" "namespace") results))))
      (dolist (alias (local-aliases ns))
        (when (matches-name alias tail #\.)
          (push (dict "candidate" (concatenate 'string alias "/") "type" "namespace") results))))
    (if (and locals (not slash) (not (find #\' literal)))
        (add-local-candidates locals head tail results)
        results)))

(defun completion-options (options extras)
  (let ((set (miriclj::make-data :set nil)))
    (dolist (key extras)
      (setf set (miriclj::conj-one set (miriclj::keyword-value key))))
    (miriclj::assoc-pair (option-value options) (miriclj::keyword-value "extra-metadata") set)))

(defun service-result (job)
  (let* ((lookup (equal (field job "op") "lookup"))
         (ns (field job "ns" (session-name (request-session job))))
         (name (field job (if lookup "sym" "prefix")))
         (custom (or (qualified-var (field job (if lookup "lookup-fn" "complete-fn")))
                     (miriclj::read-var
                       (if lookup "nrepl.middleware.lookup/*lookup-fn*"
                           "nrepl.middleware.completion/*complete-fn*")))))
    (unless (and (stringp ns) (stringp name))
      (error "A namespace and ~A must be strings." (if lookup "symbol" "prefix")))
    (if lookup
        (dict "info"
              (if custom
                  (wire-value (miriclj::invoke-value-2 custom (miriclj::%name :symbol ns)
                                                        (miriclj::%name :symbol name)))
                  (lookup-info ns name (field job "context"))))
        (let* ((options (field job "options" (dict)))
               (extra (field job "extra-metadata" (gethash "extra-metadata" options)))
               (context (field job "context" (gethash "context" options))))
          (unless (and (listp extra) (every #'stringp extra)) (error "Invalid extra-metadata."))
          (dict "completions"
                (if custom
                    (wire-value (miriclj::invoke-value-3 custom name (miriclj::%name :symbol ns)
                                                          (completion-options options extra)))
                    (sort (var-candidates name (if (gethash ns miriclj::*namespaces*) ns "user") extra context)
                          #'string< :key (lambda (v) (gethash "candidate" v)))))))))

(defun queue-query (request)
  (queue-job request (lambda (job) (with-session job (lambda () (service-result job)))) t))

(register "lookup" 'queue-query "Resolve a symbol and return its public metadata."
          (dict "sym" "Symbol name.")
          (dict "ns" "Resolution namespace." "lookup-fn" "Qualified function of namespace and symbol."
                "context" "Enclosing form with the symbol replaced by __prefix__.")
          (dict "info" "Symbol metadata."))
(register "completions" 'queue-query "Complete names in a live namespace."
          (dict "prefix" "Prefix to complete.")
          (dict "ns" "Resolution namespace." "complete-fn" "Qualified completion function."
                "options" "Use extra-metadata for docs and arglists."
                "context" "Enclosing form with the symbol replaced by __prefix__.")
          (dict "completions" "Candidates with type and namespace."))
