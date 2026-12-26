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

(defun guest-source-path-p (file)
  ;; Use only an existing registry path. Never construct one from an
  ;; editor URI or libspec, or traverse parent/wildcard components.
  (and (stringp file) (<= 5 (length file) 1024)
       (not (find-if (lambda (c) (or (< (char-code c) 32) (find c ":*?[]\\"))) file))
       (not (search "/../" file)) (not (eql 0 (search "../" file)))
       (or (string= file ".clj" :start1 (- (length file) 4))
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

(defun loaded-exports (session ns name)
  (when (gethash ns miriclj::*namespaces*)
    (let* ((cache (session-sources session)) (old (gethash ns cache))
           (hint (or (and old (indexed-source-var old))
                     (miriclj::find-var (miriclj::qualified-name ns name)))))
      ;; Try the same supplying Var first. Missing metadata on built-ins
      ;; must not cause a full registry walk on every diagnostic request.
      (multiple-value-bind (file var)
          (miriclj.editor:namespace-source ns hint (or (not old) (indexed-source-path old)))
        (let* ((path (and (guest-source-path-p file) file))
               (stamp (and path (ignore-errors (file-write-date path)))))
          (when (and path (gethash (concatenate 'string "file://" path) (session-documents session)))
            (return-from loaded-exports nil))
          (unless (and old (eq path (indexed-source-path old)) (eql stamp (indexed-source-stamp old)))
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

(defun live-signature (var)
  (let ((root (miriclj::clj-var-root var)))
    (when (and (miriclj::clj-function-p root) (not (miriclj::clj-var-macro-p var)))
      (cons (and (miriclj::clj-function-variadic root) (miriclj::clj-function-limit root))
            (mapcar #'car (miriclj::clj-function-fixed root))))))

(defun required-facts (exports ns name)
  (cond ((eq exports :live)
         ;; A compiled library may have no readable source. Never invoke
         ;; a Var, a user metadata protocol, or a lazy :arglists sequence.
         (let ((var (miriclj::find-var (miriclj::qualified-name ns name))))
           (if var
               (cons (miriclj::truthy-p (gethash "private" (miriclj.editor:stored-var-meta var 1024)))
                     (live-signature var))
               :missing)))
        (exports
         (multiple-value-bind (item present) (gethash name exports)
           (cond (item (cons (binding-private item) (binding-arities item)))
                 ((not (or present (nth-value 1 (gethash :incomplete exports)))) :missing))))))

(defun sibling-var-p (session doc ns name)
  (let ((provider (gethash ns (open-namespaces session))))
    (when (and provider (not (eq provider doc)))
      (loop for other being the hash-values of (session-documents session)
            thereis (and (not (eq other doc)) (member ns (supplied-namespaces other) :test #'equal)
                         (nth-value 1 (gethash name (open-exports other ns))))))))

(defun global-name-known-p (session doc lookup name)
  ;; Mirror resolve-qualified without interning core Vars or consulting
  ;; the value of a Var. Record the answer for later diagnostic pulls.
  (let* ((mode (car lookup)) (ns (cdr lookup)) (key (miriclj::qualified-name ns name)))
    (not (null
          (or (and (member mode '(:bare :core))
                   (miriclj::find-var (miriclj::qualified-name "clojure.core" name)))
              (and (not (eq mode :core))
                   (or (miriclj::find-var key)
                       (and (not (eq mode :current))
                            (or (gethash key miriclj::*namespace-refers*)
                                (gethash (gethash key miriclj::*namespace-aliases*) miriclj::*module-specifiers*)))
                       (sibling-var-p session doc ns name))))))))

(defun dependencies-changed-p (session doc &optional (affected :all))
  ;; Compare only the facts read by this caller, including negative
  ;; lookups. A change to a callee's body alone needs no new publication.
  (when (document-dependencies doc)
    (loop for ns being the hash-keys of (document-dependencies doc) using (hash-value names)
          for local = (and (consp ns) (not (eq (car ns) :module)))
          thereis (and (or (eq affected :all) (gethash (if local (cdr ns) ns) affected))
                       (let ((exports (unless local (required-exports session ns (caar names)))))
                         (loop for (name . old) in names
                               thereis (not (equal old (if local (global-name-known-p session doc ns name)
                                                          (required-facts exports ns name))))))))))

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
            when (and path (equal uri (concatenate 'string "file://" path)))
              do (setf (gethash ns affected) t)))
    (if doc (setf (gethash uri published) new) (remhash uri published))
    affected))

(defun check-local-calls (session scope mode calls dependencies)
  (let* ((ns (lint-scope-namespace scope)) (doc (lint-scope-doc scope))
         (declared (namespace-declarations doc ns)) (lookup (cons mode ns)))
    (unless (document-incomplete-index doc)
      (loop for name being the hash-keys of calls using (hash-value sites)
            for entry = (unless (eq mode :core) (gethash name (lint-scope-vars scope)))
            for site = (and entry (lint-name-site entry))
            for prior = (and declared (not (eq mode :core)) (gethash name declared))
            do
        ;; Definitions are visible in their own bodies. A later defn
        ;; without a preceding declare cannot satisfy an earlier use.
        (let ((checked nil) (known nil))
          (loop for (node) in sites for head = (call-site node)
                unless (or (and entry (or (not site) (<= (node-start site) (node-start head))))
                           (and prior (<= (node-start prior) (node-start head)))) do
            (unless checked
              (setf known (global-name-known-p session doc lookup name) checked t)
              (push (cons name known) (gethash lookup dependencies)))
            (unless known
              (lint-unresolved scope head (if (member mode '(:bare :excluded))
                                              "unresolved-symbol" "unresolved-var")))))))))

(defun check-required-calls (session scope groups)
  (let ((dependencies (make-hash-table :test 'equal)))
    (maphash
     (lambda (ns calls)
       (checkpoint)
       (if (keywordp ns)
           (check-local-calls session scope ns calls dependencies)
           (let ((exports (required-exports session ns (loop for key being the hash-keys of calls return key))))
             (loop for name being the hash-keys of calls using (hash-value sites)
                   for facts = (required-facts exports ns name) do
               (push (cons name facts) (gethash ns dependencies))
               (when facts
                 (loop for (node . count) in sites do
                   (cond ((eq facts :missing) (lint-unresolved scope (call-site node) "unresolved-var"))
                         (t (when (car facts)
                              (lint-check scope node "private-call" (miriclj::qualified-name ns name)
                                          (lint-scope-namespace scope) ns))
                            (when count (lint-call-arity scope node name (cdr facts) count ns))))))))))
     groups)
    dependencies))

(defun analyze-clojure-lints (session doc)
  (let ((scope (make-lint-scope :doc doc)) (results (js:array))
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
          (loop for (ns name node count) in (lint-summary-calls summary)
                for calls = (or (gethash ns groups)
                                (setf (gethash ns groups) (make-hash-table :test 'equal)))
                do (push (cons node count) (gethash name calls)))
          (dolist (item (lint-summary-results summary))
            (push (if (zerop shift) item
                      (list* (+ shift (first item)) (+ shift (second item)) (cddr item)))
                  findings))))
      ;; Unused namespace and private Var checks combine uses from every
      ;; region, including those after the declaration. Always redo them.
      (setf (lint-scope-results scope) findings)
      (unless (lint-scope-ambiguous scope)
        (loop for entry across names do (lint-unused scope entry)))
      (let ((dependencies (when (plusp (hash-table-count groups))
                            (check-required-calls session scope groups))))
        (emit-lint-findings session doc (lint-scope-results scope) results)
        (setf (document-dependencies doc) dependencies)))
    results))
