;;;; Cross-file checks use declarations only. Never lint or evaluate a
;;;; dependency recursively, even when two namespaces require each other.
(in-package #:miricl-lsp)

(defun supplied-namespaces (doc)
  (or (document-provides doc)
      (when (or (document-definitions doc) (document-declarations doc)) '("user"))))

(defun open-namespaces (session)
  (or (session-open-namespaces session)
      (let ((table (make-hash-table :test 'equal)))
        (maphash
         (lambda (uri doc)
           (declare (ignore uri))
           (checkpoint)
           (ensure-analyzed doc)
           (dolist (ns (supplied-namespaces doc))
             (setf (gethash ns table) (if (gethash ns table) :ambiguous doc))))
         (session-documents session))
        (setf (session-open-namespaces session) table))))

(defun exported-signature (binding)
  (let* ((form (binding-form binding)) (op (operator-name form))
         (tail (lint-function-tail (cddr (parts form)))))
    (cond ((member op '("defn" "defn-") :test #'equal) (lint-signature nil tail))
          ((and (equal op "def") (null (cdr tail)))
           (function-value-signature (binding-document binding) (first tail))))))

(defun namespace-exports (doc ns &optional open)
  ;; A table, even an empty one, takes precedence over the live registry.
  ;; Open definitions also supply parameter names and documentation. Do
  ;; not retain a closed file's document, source text or syntax tree.
  (let ((table (make-hash-table :test 'equal)))
    (unless (document-problems doc)
      (dolist (item (document-definitions doc))
        (when (and (equal ns (binding-owner item))
                   (member (binding-kind item) '(:function :variable :macro)))
          (let ((name (binding-name item)))
            (setf (gethash name table)
                  (unless (nth-value 1 (gethash name table))
                    (let ((export (if open item
                                      (make-binding :owner ns :name name :kind (binding-kind item)
                                                    :private (binding-private item)
                                                    :hidden (binding-hidden item)))))
                      (setf (binding-arities export) (exported-signature item))
                      export))))))
      ;; A declaration or duplicate definition establishes existence,
      ;; but cannot supply a unique signature or visibility.
      (let ((declared (namespace-declarations doc ns)))
        (when declared
          (loop for name being the hash-keys of declared
                unless (gethash name table) do (setf (gethash name table) nil)))))
    ;; An incomplete index still describes the names we saw. Its
    ;; negative lookups supply no evidence that a Var is absent.
    (when (or (document-problems doc) (document-incomplete-index doc))
      (setf (gethash :incomplete table) nil))
    table))

(defun open-exports (doc ns)
  (let ((exports (or (document-exports doc)
                     (setf (document-exports doc) (make-hash-table :test 'equal)))))
    (or (gethash ns exports)
        (setf (gethash ns exports) (namespace-exports doc ns t)))))

(defun index-closed-document (doc)
  ;; Preserve the declaration sites, including duplicates, separately
  ;; from the merged signature table. The line index and text serve SPAN
  ;; and the subsequent use pass. Neither retains a scanner region.
  (analyze-document doc)
  (dolist (ns (supplied-namespaces doc)) (open-exports doc ns))
  (flet ((detach (site)
           (make-node :kind (node-kind site) :begin (node-start site) :finish (node-end site))))
    (dolist (item (document-definitions doc))
      (setf (binding-form item) (detach (binding-form item))
            (binding-site item) (detach (binding-site item))))
    (when (document-declarations doc)
      (loop for names being the hash-values of (document-declarations doc) do
        (maphash (lambda (name site) (setf (gethash name names) (detach site))) names))))
  (setf (document-forms doc) nil (document-regions doc) nil
        (document-comments doc) nil (document-contexts doc) nil))

(defun guest-source-path-p (file)
  ;; Use only an existing registry path. Never construct one from an
  ;; editor URI or libspec, or traverse parent/wildcard components.
  (and (stringp file) (<= 5 (length file) 1024)
       (not (find-if (lambda (c) (or (< (char-code c) 32) (find c ":*?[]\\"))) file))
       (not (search "/../" file)) (not (eql 0 (search "../" file)))
       (or (string= file ".clj" :start1 (- (length file) 4))
           (string= file ".cljs" :start1 (- (length file) 5))
           (string= file ".cljc" :start1 (- (length file) 5)))))

(defun scan-namespace-source (path ns)
  (with-open-file (stream path :if-does-not-exist nil)
    (when stream
      (let ((size (file-length stream)))
        (when (and size (<= 0 size) (< size array-dimension-limit))
          (let* ((text (make-string size)) (end (read-sequence text stream))
                 (doc (snapshot path 0 (if (= size end) text (subseq text 0 end)))))
            (analyze-document doc)
            (when (and (null (document-problems doc))
                       (equal (document-provides doc) (list ns)))
              (values (namespace-exports doc ns) end))))))))

(defstruct indexed-source path var stamp exports (size 0))

(defun clear-source-cache (session)
  (clrhash (session-sources session))
  (setf (session-source-size session) 0))

(defun namespace-source-uri (session path)
  (or (project-file-uri session (namestring (merge-pathnames path)))
      (concatenate 'string "file://" path)))

(defun loaded-exports (session ns name)
  (when (gethash ns miriclj::*namespaces*)
    (let* ((cache (session-sources session)) (old (gethash ns cache))
           (hint (or (and old (indexed-source-var old))
                     (miriclj::find-var (miriclj::qualified-name ns name)))))
      ;; Try the same supplying Var first. Missing metadata on built-ins
      ;; must not cause a full registry walk on every diagnostic request.
      (multiple-value-bind (file var editor-file)
          (miriclj.editor:namespace-source ns hint (or (not old) (indexed-source-path old)))
        (let* ((mapped (recorded-source-path session file editor-file))
               (path (and (guest-source-path-p mapped) mapped))
               (stamp (and path (ignore-errors (file-write-date path)))))
          (when (and path (gethash (namespace-source-uri session path) (session-documents session)))
            (return-from loaded-exports nil))
          (unless (and old (equal path (indexed-source-path old)) (eql stamp (indexed-source-stamp old)))
            (multiple-value-bind (exports size)
                (when path (ignore-errors (scan-namespace-source path ns)))
              ;; Charge the original source length even though only its
              ;; signatures survive. A cache eviction loses no diagnostics.
              (when old (decf (session-source-size session) (indexed-source-size old)))
              (when (> (+ (session-source-size session) (or size 0)) +source-cache-limit+)
                (clear-source-cache session))
              (incf (session-source-size session) (or size 0))
              (setf old (make-indexed-source :path path :var var :stamp stamp
                                             :exports exports :size (or size 0))
                    (gethash ns cache) old)))
          (or (indexed-source-exports old) :live))))))

(defun required-exports (session ns name)
  (when (and (consp ns) (eq (car ns) :module))
    (return-from required-exports (module-export-index (cdr ns))))
  (let ((doc (gethash ns (open-namespaces session))))
    (cond ((eq doc :ambiguous) nil)
          (doc (open-exports doc ns))
          (t (loaded-exports session ns name)))))

(defun public-export-names (exports ns)
  ;; A wildcard refer depends on the public name set, even names that
  ;; were absent last time. Arity and macro facts are tracked separately.
  (let ((names nil))
    (cond
      ((eq exports :live)
       (dolist (var (miriclj.editor:registry-vars ns))
         (checkpoint)
         (unless (miriclj::truthy-p (gethash "private" (miriclj.editor:stored-var-meta var 1024)))
           (push (subseq (miriclj::clj-var-qualified-name var) (1+ (length ns))) names))))
      ((or (not exports) (nth-value 1 (gethash :incomplete exports)))
       (return-from public-export-names :unknown))
      (t (loop for name being the hash-keys of exports using (hash-value item)
               unless (and item (binding-private item)) do (push name names))))
    (sort names #'string<)))

(defun refer-all-owners (session namespaces &optional dependencies)
  ;; Each local spelling maps to the original public Var, including
  ;; names renamed by USE. Cache the unfiltered set for invalidation.
  (let ((owners (make-hash-table :test 'equal)))
    (loop for (ns . filters) in namespaces do
      (let ((names (public-export-names (required-exports session ns "") ns)))
        (when dependencies (setf (gethash ns dependencies) (list (cons :all names))))
        (when (eq names :unknown) (return-from refer-all-owners nil))
        (dolist (name names)
          (let* ((local (import-local-name name filters)) (old (gethash local owners))
                 (target (cons ns name)))
            (when local
              (setf (gethash local owners) (if (and old (not (equal old target))) :ambiguous target)))))))
    owners))

(defun lint-refer-all (scope)
  (let* ((deps (make-hash-table :test 'equal))
         (owners (refer-all-owners (lint-scope-session scope) (lint-scope-refer-all scope) deps))
         (names (lint-scope-names scope)))
    (setf (lint-scope-all-dependencies scope) deps)
    (if (not owners)
        (setf (lint-scope-ambiguous scope) t)
        (loop for name being the hash-keys of owners using (hash-value target)
              unless (gethash name names) do
          (let* ((ns (and (consp target) (car target))) (parent (gethash ns (lint-scope-requires scope)))
                 (entry (make-lint-name :name name :owner ns :parent parent :source (and ns (cdr target)))))
            (setf (gethash name names) entry)
            (push entry (lint-scope-pending scope)))))))

(defun live-signature (var)
  (let ((root (miriclj::clj-var-root var)))
    (when (and (miriclj::clj-function-p root) (not (miriclj::clj-var-macro-p var)))
      (cons (and (miriclj::clj-function-variadic root) (miriclj::clj-function-limit root))
            (mapcar #'car (miriclj::clj-function-fixed root))))))

(defun required-facts (exports ns name)
  ;; A unique Var supplies (private-p macro-p . arities). NIL means a
  ;; declaration without sufficient facts or an unavailable provider.
  (cond ((eq exports :live)
         ;; A compiled library may have no readable source. Never invoke
         ;; a Var, a user metadata protocol, or a lazy :arglists sequence.
         (let ((var (miriclj::find-var (miriclj::qualified-name ns name))))
           (if var
               (list* (miriclj::truthy-p (gethash "private" (miriclj.editor:stored-var-meta var 1024)))
                      (not (null (miriclj::clj-var-macro-p var))) (live-signature var))
               :missing)))
        (exports
         (multiple-value-bind (item present) (gethash name exports)
           (cond (item (list* (binding-private item) (eq (binding-kind item) :macro) (binding-arities item)))
                 ((not (or present (nth-value 1 (gethash :incomplete exports)))) :missing))))))

(defun sibling-exports (session doc ns)
  ;; In particular, several open buffers can contribute to "user".
  ;; Merge their declarations once instead of searching all documents
  ;; for each unresolved spelling. Duplicate names supply no macro facts.
  (let ((provider (gethash ns (open-namespaces session))))
    (cond ((or (not provider) (eq provider doc)) nil)
          ((not (eq provider :ambiguous)) (open-exports provider ns))
          (t
           (let ((entries (make-hash-table :test 'equal)))
             (loop for other being the hash-values of (session-documents session)
                   when (and (not (eq other doc)) (member ns (supplied-namespaces other) :test #'equal)) do
                     (checkpoint)
                     (maphash (lambda (name item)
                                (setf (gethash name entries)
                                      (unless (nth-value 1 (gethash name entries)) item)))
                              (open-exports other ns)))
             entries)))))

;; The lowerer accepts nominal class names and aliases as values. Index
;; the bundled type list once, just as we do for the core signatures.
(defparameter *lint-builtin-types*
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry miriclj::*builtin-type-names* table)
      (setf (gethash (first entry) table) t)
      (dolist (alias (second entry)) (setf (gethash alias table) t)))))

(defun global-name-kind (lookup siblings name)
  ;; Mirror resolve-qualified without interning core Vars or consulting
  ;; the value of a Var. A macro can replace a function between pulls.
  (let* ((mode (car lookup)) (ns (cdr lookup)) (key (miriclj::qualified-name ns name)))
    (flet ((kind (target)
             (let ((var (miriclj::find-var target)))
               (when var (if (miriclj::clj-var-macro-p var) :opaque :value)))))
      (or (unless (eq mode :core)
            (or (kind key)
                (unless (eq mode :current)
                  (let ((referred (gethash key miriclj::*namespace-refers*)))
                    (cond ((eq referred :unmapped) (return-from global-name-kind nil))
                          (referred (or (kind referred) :opaque))
                          ((gethash (gethash key miriclj::*namespace-aliases*) miriclj::*module-specifiers*)
                           :value))))
                (when siblings
                  (multiple-value-bind (item present) (gethash name siblings)
                    (when present
                      (if (and item (not (eq (binding-kind item) :macro))) :value :opaque))))))
          (and (member mode '(:bare :core)) (kind (miriclj::qualified-name "clojure.core" name)))
          (and (eq mode :bare) (gethash name *lint-builtin-types*) :value)))))

(defun local-source-p (source)
  (and (consp source) (not (eq (car source) :module))))

(defun lookup-exports (session doc source name)
  (if (local-source-p source)
      (unless (eq (car source) :core) (sibling-exports session doc (cdr source)))
      (required-exports session source (if (eq name :all) "" name))))

(defun lookup-facts (session source exports name)
  (when (eq name :all) (return-from lookup-facts (public-export-names exports source)))
  (if (local-source-p source)
      (global-name-kind source exports name)
      (let ((facts (required-facts exports source name)))
        (unless (and (eq facts :missing) (stringp source) (project-incomplete-p session))
          facts))))

(defstruct lint-provider source exports (facts (make-hash-table :test 'equal)))

(defun lint-name-facts (scope mode name)
  ;; Share one lookup per name between operand decisions, region replay
  ;; and the final checks. Keep provider trees out of saved dependencies.
  (let* ((providers (lint-scope-providers scope))
         (provider
           (or (gethash mode providers)
               (let* ((source (if (keywordp mode) (cons mode (lint-scope-namespace scope)) mode))
                      (exports (lookup-exports (lint-scope-session scope) (lint-scope-doc scope) source name)))
                 (setf (gethash mode providers) (make-lint-provider :source source :exports exports)))))
         (table (lint-provider-facts provider)))
    (multiple-value-bind (facts found) (gethash name table)
      (if found facts
          (setf (gethash name table)
                (lookup-facts (lint-scope-session scope)
                              (lint-provider-source provider) (lint-provider-exports provider) name))))))

(defun operand-mode (scope lookup)
  (let* ((mode (lint-lookup-mode lookup))
         (facts (lint-name-facts scope mode (lint-lookup-key lookup))))
    (cond ((keywordp mode) (if (eq facts :opaque) :opaque :code))
          ((eq facts :missing) :code)
          ((or (not facts) (second facts)) :opaque)
          (t :code))))

(defun dependencies-changed-p (session doc &optional (affected :all) (dependencies (document-dependencies doc)))
  ;; Compare only the facts read by this caller, including negative
  ;; lookups. A change to a callee's body alone needs no new publication.
  (when dependencies
    (loop for ns being the hash-keys of dependencies using (hash-value names)
          for local = (local-source-p ns)
          thereis (and (or (eq affected :all) (gethash (if local (cdr ns) ns) affected))
                       (let ((exports (lookup-exports session doc ns (caar names))))
                         (loop for (name . old) in names
                               thereis (not (equal old (lookup-facts session ns exports name)))))))))

(defun affected-namespaces (session uri doc)
  ;; Compare with the last publication, even after several coalesced edits
  ;; or a namespace rename. Keep no old syntax trees alive.
  (let* ((published (session-published-namespaces session))
         (old (gethash uri published)) (new (and doc (supplied-namespaces doc)))
         (affected (make-hash-table :test 'equal)))
    (dolist (ns old) (setf (gethash ns affected) t))
    (dolist (ns new) (setf (gethash ns affected) t))
    (when (or (not old) (not doc))
      (loop for ns being the hash-keys of (session-sources session) using (hash-value entry)
            for path = (indexed-source-path entry)
            when (and path (equal uri (namespace-source-uri session path)))
              do (setf (gethash ns affected) t)))
    (if doc (setf (gethash uri published) new) (remhash uri published))
    affected))

(defun check-local-names (scope mode names dependencies)
  (let* ((ns (lint-scope-namespace scope)) (doc (lint-scope-doc scope))
         (declared (namespace-declarations doc ns)) (lookup (cons mode ns)))
    (unless (document-incomplete-index doc)
      (loop for name being the hash-keys of names using (hash-value sites)
            for entry = (unless (eq mode :core) (gethash name (lint-scope-vars scope)))
            for site = (and entry (lint-name-site entry))
            for prior = (and declared (not (eq mode :core)) (gethash name declared))
            do
        ;; Definitions are visible in their own bodies. A later defn
        ;; without a preceding declare cannot satisfy an earlier use.
        (let ((checked nil) (known nil))
          (loop for use in sites for head = (reference-site (lint-lookup-node use))
                for visible = (or (and entry (or (not site) (<= (node-start site) (node-start head))))
                                  (and prior (<= (node-start prior) (node-start head))))
                ;; A declaration establishes existence. If the walk used
                ;; a provider to classify the operands, a later macro
                ;; definition can still change this region's findings.
                when (or (not visible) (lint-lookup-operands use)) do
            (unless checked
              (setf known (lint-name-facts scope mode name) checked t)
              (push (cons name known) (gethash lookup dependencies)))
            (unless (or visible known)
              (lint-unresolved scope head (if (member mode '(:bare :excluded))
                                              "unresolved-symbol" "unresolved-var")))))))))

(defun check-name-uses (scope groups)
  (let ((dependencies (or (lint-scope-all-dependencies scope) (make-hash-table :test 'equal))))
    (maphash
     (lambda (ns names)
       (checkpoint)
       (if (keywordp ns)
           (check-local-names scope ns names dependencies)
           (loop for name being the hash-keys of names using (hash-value sites)
                 for facts = (lint-name-facts scope ns name) do
             (push (cons name facts) (gethash ns dependencies))
             (when facts
               (loop for use in sites for node = (lint-lookup-node use) for count = (lint-lookup-count use) do
                 (cond ((eq facts :missing) (lint-unresolved scope (reference-site node) "unresolved-var"))
                       (t (when (and (car facts) (not (eq count :value)))
                            (lint-check scope node "private-call" (miriclj::qualified-name ns name)
                                        (lint-scope-namespace scope) ns))
                          (when (integerp count) (lint-call-arity scope node name (cddr facts) count ns)))))))))
     groups)
    dependencies))

(defun analyze-clojure-lints (session doc)
  (let ((scope (make-lint-scope :session session :doc doc)) (results (js:array))
        (groups (make-hash-table :test 'equal)))
    (lint-declarations scope doc)
    (let* ((findings (lint-scope-results scope))
           (names (coerce (lint-scope-pending scope) 'vector))
           (layout (lint-layout scope names)))
      (dolist (region (document-regions doc))
        (checkpoint)
        (let* ((summary (or (lint-region scope region names layout)
                            (return-from analyze-clojure-lints results)))
               (shift (- (region-start region) (lint-summary-start summary))))
          (loop for use in (lint-summary-lookups summary)
                for ns = (lint-lookup-mode use)
                for refs = (or (gethash ns groups)
                                (setf (gethash ns groups) (make-hash-table :test 'equal)))
                do (push use (gethash (lint-lookup-key use) refs)))
          (dolist (item (lint-summary-results summary))
            (push (if (zerop shift) item
                      (list* (+ shift (first item)) (+ shift (second item)) (cddr item)))
                  findings))))
      ;; Unused namespace and private Var checks combine uses from every
      ;; region, including those after the declaration. Always redo them.
      (setf (lint-scope-results scope) findings)
      (unless (lint-scope-ambiguous scope)
        (loop for entry across names do (lint-unused scope entry)))
      (let ((dependencies (when (or (lint-scope-all-dependencies scope) (plusp (hash-table-count groups)))
                            (check-name-uses scope groups))))
        (emit-lint-findings session doc (lint-scope-results scope) results)
        (setf (document-dependencies doc) dependencies)))
    results))
