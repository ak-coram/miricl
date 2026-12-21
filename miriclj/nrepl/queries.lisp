;;;; CIDER queries use the live guest registry, including changes made
;;;; outside nREPL. Never walk the registry with user callbacks active.
(in-package #:miriclj.nrepl)

(defun query-strings (job key)
  (let ((items (field job key)))
    (unless (and (listp items) (every #'stringp items))
      (error "Expected a list of strings for ~A." key))
    items))

(defun query-flag (value)
  (member value '("t" "true" "1" 1) :test #'equal))

(defun cider-var-kind (var meta)
  ;; Completion uses "var", while Eldoc and Apropos use "variable".
  (let ((kind (var-kind var meta)))
    (if (equal kind "var") "variable" kind)))

(defun cider-symbol-info (job ns eldoc)
  (let ((sym (or (field job "sym") (field job "member"))))
    (multiple-value-bind (info var meta)
        (when (and (stringp sym) (gethash ns miriclj::*namespaces*))
          (lookup-info ns sym (field job "context")))
      (unless info
        (return-from cider-symbol-info (dict "status" (list (if eldoc "no-eldoc" "no-info")))))
      (let* ((forms (gethash "forms" info))
             (module (gethash "js-kind" info))
             (signature (and module (gethash "arglists" info)))
             (args (and meta (meta-field meta "arglists")))
             (signatures (when (or (miriclj::kindp args :list) (miriclj::kindp args :vector))
                           (remove-if-not (lambda (v) (miriclj::kindp v :vector))
                                          (miriclj::data-items args)))))
        (cond (eldoc
               (dict "name" (gethash "name" info) "ns" (gethash "ns" info)
                     "type" (cond (var (cider-var-kind var meta))
                                  (module (if (equal module "function") "function" "variable"))
                                  (t "special-form"))
                     "docstring" (gethash "doc" info "")
                     "eldoc" (or forms (when signature (list (list signature)))
                                 (loop for args in signatures
                                             collect (mapcar #'miriclj:pr-value (miriclj::data-items args))))))
              (t
               (cond (forms (setf (gethash "forms-str" info) (format nil "(~{~A~^ ~})" (first forms))))
                     (signatures
                      (setf (gethash "arglists-str" info)
                            (format nil "~{~A~^~%~}" (mapcar #'miriclj:pr-value signatures))))
                     ((not module) (remhash "arglists-str" info)))
               info))))))

(defun classify-symbols (job ns)
  (let ((results (dict)))
    (when (gethash ns miriclj::*namespaces*)
      (dolist (name (query-strings job "symbols"))
        (let ((var (miriclj::resolved-var ns nil (miriclj::%name :symbol name)))
              (module (or (context-info name ns nil) (module-info ns name))))
          (cond ((miriclj::special-form-name-p name) (setf (gethash name results) "special-form"))
                (module (setf (gethash name results) (gethash "type" module)))
                (var (setf (gethash name results) (var-kind var (miriclj::var-metadata var))))))))
    (dict "classification" results)))

(defun matches-pattern (pattern value)
  (miriclj::regex-advance (miriclj::regex-matcher pattern value)))

(defun queried-namespaces (job)
  (let ((patterns (mapcar #'miriclj::compile-pattern (query-strings job "exclude-regexps")))
        (exact (query-strings job "exactly"))
        (names (miricl-threads:without-interrupts
                 (loop for ns being the hash-keys of miriclj::*namespaces* collect ns))))
    (sort (remove-if (lambda (name)
                       (or (and exact (not (member name exact :test #'equal)))
                           (some (lambda (p) (matches-pattern p name)) patterns)))
                     names)
          #'string<)))

(defun query-namespace-vars (job ns metadata)
  (let* ((query (field job "var-query" (dict)))
         (private (if (hash-table-p query) (query-flag (gethash "private?" query))
                      (error "Expected a var-query dictionary.")))
         (include (gethash "include-meta-key" query))
         (result (if metadata (dict))))
    (unless (and (listp include) (every #'stringp include)) (error "Invalid include-meta-key."))
    (dolist (var (registry-vars ns))
      (let* ((meta (miriclj::var-metadata var))
             (name (wire-name (meta-field meta "name")))
             (hidden (miriclj::truthy-p (meta-field meta "private"))))
        (when (and (or private (not hidden))
                   (or (not include) (some (lambda (key) (miriclj::truthy-p (meta-field meta key))) include)))
          (if metadata
              (let ((entry (add-hints (dict) meta t t)))
                (dolist (key '("macro" "private" "dynamic" "test" "deprecated"))
                  (when (miriclj::truthy-p (meta-field meta key)) (setf (gethash key entry) "true")))
                (setf (gethash name result) entry))
              (push name result)))))
    (dict (if metadata "ns-vars-with-meta" "ns-vars") (if metadata result (sort result #'string<)))))

(defun vars-by-name (job)
  (let ((name (field job "name")))
    (unless (stringp name) (error "Expected a Var name."))
    (let ((matches (loop for var in (registry-vars)
                         for q = (miriclj::clj-var-qualified-name var)
                         when (string= q name :start1 (1+ (position #\/ q))) collect q)))
      ;; cider-run expects a printed sequence here.
      (dict "var-list" (format nil "(~{~A~^ ~})" (sort matches #'string<))))))

(defun query-apropos (job)
  (let* ((docs (query-flag (field job "docs?")))
         (privates (query-flag (field job "privates?")))
         (scope (field job "search-ns"))
         (query (field job "query"))
         (pattern nil) (names nil)
         (matches nil))
    (unless (and (stringp query) (or (not scope) (stringp scope)))
      (error "Expected a search string and optional namespace."))
    (handler-case
        (setf names (queried-namespaces job)
              pattern (miriclj::compile-pattern
                        (if (query-flag (field job "case-sensitive?")) query (concatenate 'string "(?i)" query))))
      (error (c) (return-from query-apropos
                   (dict "status" '("error" "apropos-regexp-error") "error-msg" (princ-to-string c)))))
    (dolist (var (registry-vars scope))
      (let* ((q (miriclj::clj-var-qualified-name var))
             (owner (subseq q 0 (position #\/ q))))
        (when (and (member owner names :test #'equal) (or docs (matches-pattern pattern q)))
          (let* ((meta (miriclj::var-metadata var)) (doc (meta-field meta "doc")))
            (when (and (or privates (not (miriclj::truthy-p (meta-field meta "private"))))
                       (or (not docs) (and (stringp doc) (matches-pattern pattern doc))))
              (push (dict "name" q "type" (cider-var-kind var meta)
                          "doc" (if (stringp doc) doc "")) matches))))))
    (dict "apropos-matches" (sort matches #'string< :key (lambda (v) (gethash "name" v))))))

(defvar *namespace-sources* (dict))

(defun record-namespace-source (form)
  (let ((source (miriclj::form-file form)))
    (when (and (equal "ns" (miriclj::operator-name form))
               (stringp source) (plusp (length source)) (char/= #\< (char source 0)))
      (setf (gethash miriclj::*current-namespace* *namespace-sources*) source))))

(defun query-path (ns)
  (let ((path (or (gethash ns *namespace-sources*)
                  (loop for var in (registry-vars ns)
                        for file = (meta-field (miriclj::var-metadata var) "file")
                        when (and (stringp file) (plusp (length file)) (char/= #\< (char file 0)))
                          return file))))
    (if path (dict "path" path) (dict))))

(defun known-alias-targets ()
  ;; :require can record an alias or a referred name before loading
  ;; the target namespace. Include both registries when suggesting names.
  (let ((targets (dict)))
    (miricl-threads:without-interrupts
      (loop for ns being the hash-keys of miriclj::*namespaces*
            do (setf (gethash ns targets) t))
      (loop for ns being the hash-values of miriclj::*namespace-aliases*
            do (setf (gethash (display-owner ns) targets) t))
      (loop for q being the hash-values of miriclj::*namespace-refers*
            do (setf (gethash (display-owner (subseq q 0 (position #\/ q))) targets) t)))
    (sort (loop for name being the hash-keys of targets collect name) #'string<)))

(defun query-alias (job)
  ;; Guest applications can be loaded from buffers without a project
  ;; filesystem. Count each namespace's live alias once.
  (let ((alias (field job "alias")) (counts (dict)) (result nil))
    (unless (stringp alias) (error "Expected an alias."))
    (miricl-threads:without-interrupts
      (loop for key being the hash-keys of miriclj::*namespace-aliases* using (hash-value target)
            when (string= key alias :start1 (1+ (position #\/ key)))
              do (incf (gethash (display-owner target) counts 0))))
    (maphash (lambda (name count)
               (push (dict "ns" name "source" "project" "count" count) result)) counts)
    (dict "candidates"
          (or (sort result #'> :key (lambda (row) (gethash "count" row)))
              (loop for name in (query-strings job "preferred") collect (dict "ns" name "source" "preferred"))
              (loop for name in (known-alias-targets)
                    when (string= name alias :start1 (1+ (or (position #\. name :from-end t) -1)))
                      collect (dict "ns" name "source" "suggested"))))))

(defun displayed-symbol (name mode ns aliases)
  (let ((separator (miriclj::namespace-separator name)))
    (if (or (not separator) (equal mode "qualified")) name
        (let ((owner (subseq name 0 separator)) (short (subseq name (1+ separator))))
          (cond ((or (equal mode "none") (equal name (miriclj::resolve-qualified short ns))) short)
                ((rassoc owner aliases :test #'equal)
                 (miriclj::qualified-name (car (rassoc owner aliases :test #'equal)) short))
                (t name))))))

(defun display-expansion (job ns)
  ;; Walk syntax rather than replacing printed names inside strings. Share
  ;; the compiler's expansion and size limits across recursive expansion.
  (let* ((expander (field job "expander" "macroexpand"))
         (mode (field job "display-namespaces" "qualified"))
         (print-meta (query-flag (field job "print-meta")))
         (code (field job "code"))
         (miriclj::*macro-expansions-left* 4096)
         (miriclj::*diagnostic-steps* nil)
         (remaining 65536)
         (aliases (loop for alias in (local-aliases ns)
                        collect (cons alias (gethash (miriclj::qualified-name ns alias)
                                                      miriclj::*namespace-aliases*)))))
    (unless (and (stringp code) (member mode '("none" "qualified" "tidy") :test #'equal)
                 (member expander '("macroexpand" "macroexpand-1" "macroexpand-all") :test #'equal))
      (error "Invalid macroexpand request."))
    (let* ((reader (miriclj::make-source-reader code)) (form (miriclj::read-form reader)))
      (unless (and form (not (miriclj::read-form reader))) (error "Expected a single form."))
      (with-output-to-string (stream)
        (labels ((emit (input depth)
                   (when (or (> depth 128) (minusp (decf remaining))) (error "Expansion too large."))
                   (let* ((node (cond ((and (plusp depth) (not (equal expander "macroexpand-all"))) input)
                                      ((equal expander "macroexpand-1") (miriclj::expand-language-once input nil))
                                      (t (miriclj::language-expand input nil))))
                          (kind (miriclj::form-kind node)) (value (miriclj::form-value node))
                          (delimiters (assoc kind '((:list "(" ")") (:vector "[" "]") (:map "{" "}")
                                                    (:set "#{" "}") (:js-array "#js [" "]") (:js-object "#js {" "}")))))
                     (when (and print-meta (miriclj::form-meta node))
                       (format stream "^~A " (miriclj:pr-value (miriclj::form-meta node))))
                     (cond (delimiters
                            (write-string (second delimiters) stream)
                            (loop for child in value for i from 0 do
                              (when (plusp i) (write-char #\Space stream))
                              (emit child (1+ depth)))
                            (write-string (third delimiters) stream))
                           ((eq kind :symbol) (write-string (displayed-symbol value mode ns aliases) stream))
                           (t (miriclj::write-clj-value (miriclj::quoted-value node) stream))))))
          (emit form 0))))))

(defun query-expansion (job ns)
  (let ((namespace (gethash ns miriclj::*namespaces*)))
    (unless namespace (error "No such namespace: ~A" ns))
    (miriclj::call-with-var-bindings
      (list (cons (dynamic-var "*ns*") namespace))
      (lambda () (dict "expansion" (display-expansion job ns))))))

(defun cider-query (job)
  (let ((op (field job "op")) (ns (field job "ns" (session-name (request-session job)))))
    (unless (stringp ns) (error "Expected a namespace name."))
    (cond ((equal op "cider/info") (cider-symbol-info job ns nil))
          ((equal op "cider/eldoc") (cider-symbol-info job ns t))
          ((equal op "cider/classify-symbols") (classify-symbols job ns))
          ((equal op "cider/ns-list") (dict "ns-list" (queried-namespaces job)))
          ((equal op "cider/ns-vars") (query-namespace-vars job ns nil))
          ((equal op "cider/ns-vars-with-meta") (query-namespace-vars job ns t))
          ((equal op "cider/ns-list-vars-by-name") (vars-by-name job))
          ((equal op "cider/ns-path") (query-path ns))
          ((equal op "cider/resolve-alias") (query-alias job))
          ((equal op "cider/apropos") (query-apropos job))
          ((equal op "cider/macroexpand")
           (handler-case (query-expansion job ns)
             (error (c) (write-line (princ-to-string c) *error-output*)
                        (dict "status" '("error" "macroexpand-error") "message" (princ-to-string c))))))))

(defun queue-cider-query (request)
  (queue-job request (lambda (job) (with-session job (lambda () (cider-query job))))
             (not (equal (field request "op") "cider/macroexpand"))))

(register "cider/complete" 'queue-query "Complete names in a live namespace."
          (dict "prefix" "Prefix to complete.")
          (dict "ns" "Resolution namespace." "extra-metadata" "Request doc or arglists."
                "context" "Enclosing form with the symbol replaced by __prefix__.")
          (dict "completions" "Candidates with type and namespace."))
(register "cider/info" 'queue-cider-query "Resolve a Clojure symbol."
          (dict "sym" "Symbol name.")
          (dict "ns" "Resolution namespace." "context" "Enclosing form with the symbol replaced by __prefix__.")
          (dict "name" "Resolved name." "ns" "Owner." "arglists-str" "Signatures." "doc" "Documentation."))
(register "cider/eldoc" 'queue-cider-query "Describe a call at point."
          (dict "sym" "Operator.")
          (dict "ns" "Resolution namespace." "context" "Enclosing form with the symbol replaced by __prefix__.")
          (dict "eldoc" "Argument lists." "type" "Operator kind." "docstring" "Documentation."))
(register "cider/classify-symbols" 'queue-cider-query "Classify operators for macrostep."
          (dict "symbols" "Operator names.") (dict "ns" "Resolution namespace.")
          (dict "classification" "Map from name to kind."))
(register "cider/macroexpand" 'queue-cider-query "Expand a Clojure form."
          (dict "code" "Form to expand.")
          (dict "ns" "Expansion namespace." "expander" "macroexpand, macroexpand-1 or macroexpand-all."
                "display-namespaces" "qualified, none or tidy." "print-meta" "Include metadata.")
          (dict "expansion" "Printed expansion."))
(register "cider/ns-list" 'queue-cider-query "List loaded namespaces."
          (dict) (dict "exclude-regexps" "Filters.") (dict "ns-list" "Namespace names."))
(register "cider/ns-vars" 'queue-cider-query "List namespace Vars."
          (dict "ns" "Namespace.") (dict "var-query" "Metadata filters.") (dict "ns-vars" "Var names."))
(register "cider/ns-vars-with-meta" 'queue-cider-query "List namespace Vars with metadata."
          (dict "ns" "Namespace.") (dict "var-query" "Metadata filters.")
          (dict "ns-vars-with-meta" "Var metadata by name."))
(register "cider/ns-list-vars-by-name" 'queue-cider-query "Find Vars with a given name."
          (dict "name" "Unqualified name.") (dict) (dict "var-list" "Printed list of qualified names."))
(register "cider/ns-path" 'queue-cider-query "Locate a loaded namespace."
          (dict "ns" "Namespace.") (dict) (dict "path" "Source path when available."))
(register "cider/resolve-alias" 'queue-cider-query "Suggest namespaces from live aliases."
          (dict "alias" "Alias to resolve.") (dict "preferred" "Fallback namespaces.")
          (dict "candidates" "Ranked namespace candidates."))
(register "cider/apropos" 'queue-cider-query "Search loaded names or documentation."
          (dict "query" "Regular expression.")
          (dict "search-ns" "Namespace." "docs?" "Search documentation." "privates?" "Include private Vars."
                "case-sensitive?" "Match case." "exclude-regexps" "Namespace filters."
                "exactly" "Only search these namespaces.")
          (dict "apropos-matches" "Matching Vars."))
