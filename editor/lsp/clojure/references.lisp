;;;; Exact source uses. Share the lexical walk with diagnostics, but never
;;;; treat a speculative lint use in opaque syntax as a resolved occurrence.
(in-package #:miricl-lsp)

;; Each index belongs to a single URI and document snapshot. A local key
;; is a binding offset in that snapshot only. Global keys are (owner . name),
;; independent of the current definition's location or revision.
(defstruct occurrence key start name-start end role)
(defstruct reference-index revision all-dependencies
  (positions (make-hash-table))
  (uses (make-hash-table :test 'equal))
  (sources (make-hash-table :test 'equal))
  (live (make-hash-table :test 'equal)))

(defun index-site (scope node key name role)
  (when (and key (or (document-version (lint-scope-doc scope)) (consp key)))
    (let* ((index (lint-scope-navigation scope)) (start (node-start node))
           (end (node-end node))
           (site (make-occurrence :key key :start start :name-start (max start (- end (length name)))
                                  :end end :role role)))
      (unless (gethash start (reference-index-positions index))
        (setf (gethash start (reference-index-positions index)) site)
        (push site (gethash key (reference-index-uses index)))))))

(defun index-local (scope site name)
  (index-site scope site (node-start site) name :declaration))

(defun live-reference-facts (qualified)
  ;; A REPL can change a bare name, alias or operand interpretation
  ;; without changing any source revision. Do not retain the actual Var.
  (let ((var (miriclj::find-var qualified)))
    (list (gethash qualified miriclj::*namespace-aliases*)
          (gethash qualified miriclj::*namespace-refers*)
          (when var (if (miriclj::clj-var-macro-p var) :macro :value))
          (when var (miriclj::truthy-p (gethash "private" (miriclj.editor:stored-var-meta var 1024)))))))

(defun reference-facts (scope qualified)
  (let ((live (reference-index-live (lint-scope-navigation scope))))
    (or (gethash qualified live)
        (setf (gethash qualified live) (live-reference-facts qualified)))))

(defun source-binding (session doc owner name &optional siblings)
  ;; Ambiguous providers have no unique interface. In particular do not
  ;; fall through to a loaded copy of an edited or malformed namespace.
  (let ((provider (gethash owner (open-namespaces session))))
    (cond ((eq provider :ambiguous)
           (when (or (equal owner "user") (member owner (supplied-namespaces doc) :test #'equal))
             (let ((current (gethash (document-uri doc) (session-documents session))))
               (multiple-value-bind (item present) (gethash name (open-exports current owner))
                 (if present (values item present)
                     (let ((others (or (and siblings (gethash owner siblings))
                                       (sibling-exports session current owner))))
                       (when siblings (setf (gethash owner siblings) others))
                       (gethash name others)))))))
          (provider (gethash name (open-exports provider owner))))))

(defun source-reference-facts (session doc key siblings)
  ;; Only local declaration order is relevant to the walk. The consumer
  ;; of a resolved key always looks up the current provider's actual site.
  (let ((owner (car key)) (name (cdr key)))
    (multiple-value-bind (item present) (source-binding session doc owner name siblings)
      (cond (item (list (binding-kind item) (binding-private item)
                        (when (equal (document-uri doc) (document-uri (binding-document item)))
                          (node-start (binding-site item)))))
            (present :unknown)
            ((gethash owner (open-namespaces session)) :indexed)
            (t :unavailable)))))

(defun observed-source (scope owner name)
  (let ((sources (reference-index-sources (lint-scope-navigation scope))) (key (cons owner name)))
    (or (gethash key sources)
        (setf (gethash key sources)
              (source-reference-facts (lint-scope-session scope) (lint-scope-doc scope)
                                      key (lint-scope-providers scope))))))

(defun index-all-owner (scope context name)
  (let ((namespaces (context-refer-all context)))
    (when namespaces
      (let* ((providers (lint-scope-providers scope)) (index (lint-scope-navigation scope))
             (deps (or (reference-index-all-dependencies index)
                       (setf (reference-index-all-dependencies index) (make-hash-table :test 'equal))))
             (owners (or (gethash namespaces providers)
                         (setf (gethash namespaces providers)
                               (or (refer-all-owners (lint-scope-session scope) namespaces deps) :unknown)))))
        (unless (eq owners :unknown) (gethash name owners))))))

(defun index-global (scope node role &optional explicit-owner original)
  (let* ((doc (lint-scope-doc scope))
         (point (node-start node)) (context (context-at doc point))
         (ns (context-namespace context)) (text (atom-text node))
         (slash (miriclj::namespace-separator text))
         (local (if slash (subseq text (1+ slash)) text))
         (name (or original local))
         (prefix (and slash (subseq text 0 slash))))
    (labels
        ((record (owner kind)
           (let ((key (cons owner name)))
             (index-site scope node key local role)
             (return-from index-global (values key kind))))
         (resolve (owner)
           (when (and owner (plusp (length owner)) (plusp (length name)))
             ;; Module imports have stable identities even in stdio where
             ;; the application and its JavaScript never run.
             (when (context-module context owner) (record owner :variable))
             (let* ((own (equal owner ns)) (declared (and own (namespace-declarations doc ns)))
                    (prior (and declared (gethash name declared)))
                    (facts (observed-source scope owner name)))
               (cond
                 ((and (consp facts) (or own (not (second facts)))
                       (or (not (third facts)) (<= (third facts) point)))
                  (record owner (first facts)))
                 ((and prior (<= (node-start prior) point)) (record owner :declared))
                 ((and (not (equal owner "clojure.core"))
                       (or (eq facts :unknown) (and (not own) (not (eq facts :unavailable)))))
                  (return-from index-global nil))
                 (t
                  (let ((facts (reference-facts scope (miriclj::qualified-name owner name))))
                    (when (and (third facts) (or own (not (fourth facts))))
                      (record owner (third facts)))
                    (when (and (equal owner "clojure.core")
                               (or (miriclj::core-function name) (miriclj::special-form-name-p name)
                                   (member name '("ns" "require" "use" "declare" "in-ns" "import") :test #'equal)))
                      (record owner :builtin)))))))))
      (cond (explicit-owner (resolve explicit-owner))
            (slash
             (resolve (or (cdr (assoc prefix (context-aliases context) :test #'equal))
                          (first (reference-facts scope (miriclj::qualified-name ns prefix))) prefix)))
            (t
             (resolve ns)
             (let* ((explicit (cdr (assoc name (context-refers context) :test #'equal)))
                    (owner (unless explicit (index-all-owner scope context name)))
                    (target (or explicit (unless owner
                                           (second (reference-facts scope (miriclj::qualified-name ns name)))))))
               (cond ((or (eq owner :ambiguous) (eq target :unmapped)) nil)
                     (owner (setf name (cdr owner)) (resolve (car owner)))
                     (target
                      (let ((sep (position #\/ target)))
                        (when sep (setf name (subseq target (1+ sep))) (resolve (subseq target 0 sep)))))
                     ((not (and (context-excluded context) (gethash name (context-excluded context))))
                      (resolve "clojure.core")))))))))

(defun index-reference (scope node role)
  (let* ((name (atom-text node))
         (entry (and name (not (eq role :var)) (gethash name (lint-scope-names scope)))))
    (cond ((or (not name) (eql (char name 0) #\:) (numeric-token-p name)
               (member name '("true" "false" "nil" "&") :test #'equal)
               (anonymous-argument-p name) (miriclj::js-name-p name)) nil)
          (entry
           (when (lint-name-site entry)
             (let ((key (node-start (lint-name-site entry))))
               (index-site scope node key name role)
               (values key :local))))
          (t (index-global scope node role)))))

(defun index-require (scope op specs)
  (dolist (spec specs)
    (multiple-value-bind (lib filters) (library-spec (lint-scope-doc scope) spec op)
      (let* ((items (parts lib)) (head (or (first items) lib)) (owner (atom-text head)))
        (when owner
          (index-site scope head (cons :namespace owner) owner :read)
          (loop for (key names) on (cdr items) by #'cddr for option = (atom-text key) do
            (cond ((if filters (member option '(":only" ":exclude") :test #'equal) (equal option ":refer"))
                   (dolist (site (parts names))
                     (when (atom-text site) (index-global scope site :read owner))))
                  ((and filters (equal option ":rename"))
                   (loop for (from to) on (parts names) by #'cddr do
                     (index-global scope from :read owner)
                     (index-global scope to :read owner (atom-text from)))))))))))

(defun index-threaded (scope op args)
  ;; The inserted argument has no additional source range. A threaded
  ;; macro can assign very different meanings to the remaining forms.
  (when args
    (lint-walk scope (pop args))
    (loop with conditional = (member op '("cond->" "cond->>") :test #'equal)
          while args do
      (when conditional (lint-walk scope (pop args)))
      (let* ((step (pop args)) (listp (and step (eq (node-kind step) :list)))
             (head (if listp (first (parts step)) step)))
        (multiple-value-bind (key kind) (index-reference scope head :call)
          (declare (ignore key))
          (when (and listp (member kind '(:local :function :variable :value)))
            (lint-body scope (rest (parts step)))))))))

(defun index-operator (scope form head name args)
  ;; Only known binding macros and special forms establish new scopes.
  ;; For an opaque operator even a plain-looking argument can be data.
  (when (and name (not (or (eql (char name 0) #\:) (numeric-token-p name)
                           (miriclj::js-name-p name) (anonymous-argument-p name)
                           (member name '("true" "false" "nil") :test #'equal)
                           (miriclj::dot-name-p name) (miriclj::constructor-name-p name))))
    (multiple-value-bind (key kind) (index-reference scope head :call)
      (unless (and (consp key) (equal (car key) "clojure.core"))
        (return-from index-operator
          (if (member kind '(:local :function :variable :value)) :application :opaque)))
      (let ((op (cdr key)) (first (first args)) (second (second args)))
        (cond
          ((equal op "ns")
           (dolist (clause (cdr args))
             (when (member (operator-name clause) '(":require" ":use") :test #'equal)
               (index-require scope (operator-name clause) (cdr (parts clause)))))
           :opaque)
          ((member op '("require" "use") :test #'equal) (index-require scope op args) :opaque)
          ((equal op "declare")
           (let ((owner (context-namespace (context-at (lint-scope-doc scope) (node-start form)))))
             (dolist (site args)
               (when (atom-text site)
                 (index-site scope site (cons owner (atom-text site)) (atom-text site) :declaration))))
           :opaque)
          ((equal op "var") (index-reference scope first :var) :opaque)
          ((member op '("->" "->>" "some->" "some->>" "cond->" "cond->>" "doto") :test #'equal)
           (index-threaded scope op args)
           :opaque)
          ((equal op "set!")
           (if (atom-text first) (index-reference scope first :write)
               (when first (lint-walk scope first)))
           (lint-body scope (rest args))
           :opaque)
          ((member op '("binding" "with-redefs") :test #'equal)
           ;; These target Vars even when a lexical name shadows one.
           (loop for (site value) on (parts first) by #'cddr while value do
             (when (atom-text site) (index-global scope site :write))
             (lint-walk scope value))
           (lint-body scope (rest args))
           :opaque)
          ((equal op "letfn*")
           (let ((marker (lint-scope-stack scope)))
             (loop for (site value) on (parts first) by #'cddr while value do
               (lint-bind scope site (atom-text site)))
             (loop for pair on (parts first) by #'cddr while (second pair) do
               (lint-walk scope (second pair)))
             (lint-body scope (rest args))
             (lint-unbind scope marker))
           :opaque)
          ((equal op "handle") "catch")
          ((equal op "restart")
           (lint-function scope (rest args) op)
           :opaque)
          ((equal op "defmethod")
           (index-reference scope first :read)
           (when second (lint-walk scope second))
           (lint-function scope (cddr args) op)
           :opaque)
          ((or (and (equal op "as->") second) (and (equal op "this-as") first))
           (let ((marker (lint-scope-stack scope)))
             (when (equal op "as->") (lint-walk scope (pop args)))
             (lint-pattern scope (pop args))
             (lint-body scope args)
             (lint-unbind scope marker))
           :opaque)
          ((member op '("comment" "quote" "import" "in-ns") :test #'equal) :opaque)
          ((or (binding-vector-op-p op)
               (member op '("def" "defonce" "defn" "defn-" "defmacro" "fn" "fn*" "bound-fn"
                            "case" "catch" "do" "try" "when" "when-not") :test #'equal))
           op)
          ((or (not (eq kind :macro))
               (member op '("and" "or" "cond" "if-not" "lazy-seq" "lazy-cat" "future" "delay" "assert"
                            "dosync" "locking" "with-bindings" "with-out-str" "with-in-str")
                       :test #'equal))
           :application)
          (t :opaque))))))

(defun reference-index-current-p (session doc index)
  ;; Only a changed lookup invalidates the syntax walk. This includes
  ;; a provider becoming available after an earlier failed resolution.
  (and (not (dependencies-changed-p session doc :all (reference-index-all-dependencies index)))
       (or (= (reference-index-revision index) (session-revision session))
           (let ((siblings (make-hash-table :test 'equal)))
             (loop for key being the hash-keys of (reference-index-sources index) using (hash-value old)
                   always (progn
                            (checkpoint)
                            (equal old (source-reference-facts session doc key siblings))))))
       (loop for name being the hash-keys of (reference-index-live index) using (hash-value facts)
             always (progn (checkpoint) (equal facts (live-reference-facts name))))))

(defun reference-index (session doc)
  ;; Commit only complete indices. A cancelled walk leaves no partial
  ;; reverse links. Reconstruct one closed tree at a time from its snapshot.
  (let ((old (document-occurrences doc)))
    (when (and old (reference-index-current-p session doc old))
      (setf (reference-index-revision old) (session-revision session))
      (return-from reference-index old)))
  (ensure-analyzed doc)
  (let* ((index (make-reference-index :revision (session-revision session)))
         (tree (if (or (document-version doc) (document-problems doc)) doc
                   (analyze-document (snapshot (document-uri doc) nil (document-text doc)))))
         (scope (make-lint-scope :session session :doc tree :navigation index)))
    (unless (document-problems tree)
      (dolist (item (document-definitions tree))
        (let ((name (binding-name item)) (kind (binding-kind item)))
          (unless (eq kind :method)
            (index-site scope (binding-site item)
                        (cons (if (eq kind :namespace) :namespace (binding-owner item)) name)
                        name :declaration))))
      (dolist (form (document-forms tree))
        (checkpoint)
        (lint-walk scope form)))
    (setf (document-occurrences doc) index)))

(defun occurrence-at (session doc node)
  (when (atom-text node)
    (gethash (node-start node) (reference-index-positions (reference-index session doc)))))

(defun references (session doc node highlight params)
  (let* ((include (or highlight (field (field params "context") "includeDeclaration")))
         (target (occurrence-at session doc node))
         (key (and target (occurrence-key target))) (result (js:array)))
    (unless (or (eq include t) (null include)) (invalid))
    (unless key (return-from references result))
    (flet ((collect-sites (source)
             (checkpoint)
             (dolist (use (gethash key (reference-index-uses (reference-index session source))))
               (checkpoint)
               (let ((role (occurrence-role use)))
                 (when (or include (not (eq role :declaration)))
                   (let ((range (span session source (occurrence-name-start use) (occurrence-end use))))
                     (js:invoke result "push"
                                (if highlight
                                    (js:object "range" range "kind" (if (member role '(:declaration :write)) 3 2))
                                    (js:object "uri" (document-uri source) "range" range)))))))))
      (if (or highlight (integerp key))
          (collect-sites doc)
          (loop for source being the hash-values of (session-documents session) do
            (checkpoint)
            (when (and (document-text source) (search (cdr key) (document-text source)))
              (collect-sites source)))))
    result))
