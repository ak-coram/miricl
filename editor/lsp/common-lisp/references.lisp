;;;; A reference table belongs to exactly one document snapshot. A lexical
;;;; key names a declaration offset and binding space within that table.
;;;; Global keys contain only a space, home package and unescaped name.
(in-package #:miricl-lsp)

(defstruct occurrence key role token start end)
(defstruct reference-index sites bindings observations)

(defun name-offset (site)
  ;; Accept the whole token under the cursor. Return the original spelling
  ;; of the name, including any escapes but excluding package qualification.
  (let ((text (atom-text site)))
    (if (and text (find #\: text))
        (length (nth-value 2 (resolve-name *feature-context* text)))
        0)))

(defun record-site (site space role owner name &optional use)
  (when (and site owner name (not (equal owner "KEYWORD"))
             (not (potential-number-p (atom-text site))))
    (let* ((begin (node-start site))
           (key (if use (cons space (node-start (usage-site use))) (list* space owner name))))
      (setf (gethash begin *reference-sites*)
            (make-occurrence :key key :role role :token begin
                             :start (+ begin (name-offset site)) :end (node-end site))))))

(defun reference-variable (site role)
  (multiple-value-bind (owner name) (lint-symbol site)
    (let ((use (usage-entry owner name nil)))
      (record-site site :value role owner name
                   (unless (and use (eq (usage-declaration use) :free-special)) use)))))

(defun reference-function (site role &optional (space :function) global)
  (multiple-value-bind (owner name) (lint-symbol site)
    (record-site site space role owner name
                 (unless global (usage-entry owner name (if (eq space :setter) :setter t))))))

(defun setter-site (node)
  (let ((items (lint-list-items node)))
    (and (atom-text (second items)) (null (cddr items))
         (eq (standard-token (first items)) 'setf) (second items))))

(defun reference-place (doc node functions)
  (if (atom-text node)
      (reference-variable node :write)
      (let* ((place (lint-list-items node)) (head (first place)))
        (when (atom-text head)
          (reference-function head :write :setter)
          ;; No call to the reader accessor, no inference about its arity.
          (lint-expressions doc (cdr place) functions)))))

(defun reference-class (site)
  (multiple-value-bind (owner name) (lint-symbol site)
    (record-site site :class :read owner name)))

(defun reference-declaration (op items)
  (case op
    ((type)
     (reference-class (second items))
     (dolist (site (cddr items)) (reference-variable site :annotation)))
    ((ignore ignorable special dynamic-extent)
     (dolist (site (rest items))
       (let ((fn (case (node-kind site)
                   (:function (first (parts site)))
                   (:list (when (eq 'function (standard-token (first (parts site))))
                            (second (parts site)))))))
         (if fn (reference-function fn :annotation) (reference-variable site :annotation)))))
    ((inline notinline ftype)
     (dolist (site (if (eq op 'ftype) (cddr items) (rest items)))
       (if (setter-site site) (reference-function (setter-site site) :annotation :setter)
           (reference-function site :annotation))))))

(defun reference-superclasses (op args)
  (if (eq op 'defstruct)
      (dolist (option (rest (lint-list-items (first args))))
        (when (equal (operator-name option) ":include")
          (reference-class (second (parts option)))))
      (mapc #'reference-class (lint-list-items (second args)))))

(defun reference-designators (doc op args)
  ;; The same spelling inside arbitrary quoted data is not a use.
  (case op
    ((funcall apply)
     (let ((target (quoted-literal doc (first args))))
       (when (atom-text target) (reference-function target :call :function t))))
    ((make-instance make-condition find-class)
     (reference-class (quoted-literal doc (first args))))
    ((change-class typep)
     (reference-class (quoted-literal doc (second args))))
    ((the) (reference-class (first args)))))

(defun reference-bindings (list)
  (dolist (binding (lint-list-items list))
    (bind-usage (or (first (lint-list-items binding)) binding))))

(defun reference-loop (doc args functions)
  (let ((*uses* *uses*))
    (labels ((pattern (site)
               (cond ((atom-text site) (unless (lint-empty-list-p site) (bind-usage site)))
                     (t (mapc #'pattern (lint-list-items site))))))
      (dolist (item (miricl-editor-loop:parse-clauses args #'atom-text #'loop-item-kind
                       :report #'lint-finding :checkpoint #'checkpoint :bindings t))
        (if (and (consp item) (eq :bindings (car item)))
            (dolist (binding (cdr item))
              (pattern (if (consp binding) (second (lint-list-items (cdr binding))) binding)))
            (lint-form doc item functions))))))

(defun reference-parameters (doc parameters functions &optional specialized)
  ;; Macro and destructuring lambda lists can nest. A required method
  ;; parameter's second element denotes a specializer, not a local name.
  (let ((mode :required))
    (dolist (item (lint-list-items parameters))
      (let ((group (lint-list-items item)))
        (cond ((and (atom-text item) (eql 0 (position #\& (atom-text item))))
               (setf mode (standard-token item)))
              ((not group) (bind-usage item))
              ((and specialized (eq mode :required))
               (bind-usage (first group))
               (reference-class (second group)))
              ((member mode '(&optional &key &aux))
               (when (second group) (lint-form doc (second group) functions))
               (let* ((first (first group))
                      (site (if (and (eq mode '&key) (parts first)) (second (parts first)) first)))
                 (if (atom-text site) (bind-usage site) (reference-parameters doc site functions)))
               (when (third group) (bind-usage (third group))))
              (t (reference-parameters doc item functions)))))))

(defun binding-space (item)
  (case (binding-kind item)
    ((:function :method :macro) (if (setter-spelling-p (binding-name item)) :setter :function))
    (:class :class)
    (:namespace :namespace)
    (t :value)))

(defun readable-definition-p (item)
  (let ((doc (binding-document item)) (form (binding-form item)))
    (and (not (document-problems doc))
         (or (not (document-barrier doc)) (< (node-end form) (document-barrier doc))))))

(defun usable-definition-p (item)
  (and (readable-definition-p item)
       (current-binding-p item (canonical-name (binding-context item) item))))

(defun index-references (doc)
  ;; The walk uses the same package, signature and failed-lookup observations
  ;; as diagnostics. Build both tables privately and publish them together,
  ;; so a cancellation or changed dependency cannot leave dangling links.
  (let ((saved (document-references doc)))
    (when (and saved (observations-current-p (reference-index-observations saved)))
      (return-from index-references saved)))
  (let* ((*reference-sites* (make-hash-table)) (bindings (make-hash-table :test 'equal))
         (*mark* (list nil)) (*observations* nil) (*findings* nil)
         (*usage-barrier* 0))
    (unless (or (not (document-text doc)) (document-problems doc))
      (dolist (item (document-definitions doc))
        (let ((site (binding-site item)) (space (binding-space item))
              (*lint-package* (context-namespace (binding-context item))))
          (when (and (atom-text site) (not (eq space :namespace))
                     (or (not (document-barrier doc)) (< (node-start site) (document-barrier doc))))
            (multiple-value-bind (owner name) (lint-symbol site)
              (record-site site space :declaration owner name)))))
      ;; Closed files retain declarations and text, not expression trees.
      (let ((source (if (document-version doc) doc
                        (analyze-document (snapshot (document-uri doc) nil (document-text doc))))))
        (loop for r across (document-regions source) do
          (checkpoint)
          (dolist (form (region-forms r)) (lint-top-level source form)))))
    ;; No cursor request can address a closed document's lexical scope.
    (loop for site being the hash-values of *reference-sites*
          for key = (occurrence-key site)
          when (or (document-version doc) (consp (cdr key))) do
      (push site (gethash key bindings)))
    (setf (document-references doc)
          (make-reference-index :sites (when (document-version doc) *reference-sites*) :bindings bindings
                                :observations *observations*))))

(defun occurrence-at (index point node)
  (let ((sites (reference-index-sites index)))
    (cond ((atom-text node) (gethash (node-start node) sites))
          ;; PATH-AT deliberately treats quote syntax as opaque. Only
          ;; explicitly recognized designators were recorded inside it.
          ((and node (eq (node-kind node) :quoted))
           (loop for site being the hash-values of sites
                 when (<= (occurrence-token site) point (occurrence-end site)) return site)))))

(defun current-site-p (doc site)
  (or (not (eq (occurrence-role site) :declaration))
      (integerp (cdr (occurrence-key site)))
      (let ((item (find (occurrence-token site) (document-definitions doc)
                        :key (lambda (item) (node-start (binding-site item))))))
        (and item (usable-definition-p item)))))

(defun local-declaration (session doc point path key)
  ;; Completion has richer information for some binding forms. Only use
  ;; it when the site matches, including inside the binding list itself.
  (let ((offset (cdr key)))
    (or (find offset (local-bindings session doc point path)
              :key (lambda (item) (node-start (binding-site item))))
        (let* ((declaration (path-at doc offset)) (node (first declaration))
               (function-p (member (car key) '(:function :setter)))
               (form (if (eq (car key) :setter) (third declaration) (second declaration)))
               (params (when function-p (second (parts form)))))
          (when (atom-text node)
            (make-binding :name (atom-text node) :site node :form form :document doc
                          :kind (if function-p :function :variable)
                          :params (when params (signature-strings doc (list params)))))))))

(defun references (session doc point path params highlight)
  (let* ((declarations (or highlight (field (field params "context") "includeDeclaration")))
         (*lint-session* session) (*lint-index* (ensure-index session))
         (*source-probes* nil) (*project-probes* nil) (*facts* (make-hash-table :test 'equal))
         (out (js:array)))
    (unless (or (null declarations) (eq declarations t)) (invalid))
    (let* ((index (index-references doc))
           (site (occurrence-at index point (first path)))
           (key (and site (occurrence-key site))))
      (unless (and key (current-site-p doc site)) (return-from references out))
      (flet ((emit (source table)
               (dolist (item (gethash key (reference-index-bindings table)))
                 (checkpoint)
                 (when (and (or declarations (not (eq (occurrence-role item) :declaration)))
                            (current-site-p source item))
                   (let ((range (span session source (occurrence-start item) (occurrence-end item))))
                     (js:invoke out "push"
                       (if highlight
                           (js:object "range" range "kind"
                                      (case (occurrence-role item)
                                        ((:write :declaration) 3) (:annotation 1) (t 2)))
                           (js:object "uri" (document-uri source) "range" range))))))))
        (emit doc index)
        (unless (or highlight (integerp (cdr key)))
          (loop for other being the hash-values of (session-documents session)
                for text = (document-text other) when (and text (not (eq other doc))) do
            (checkpoint)
            ;; Discard only proven spelling misses. A single or multiple
            ;; escape can separate any two characters of the name.
            (when (or (search (cddr key) text :test #'char-equal)
                      (find #\\ text) (find #\| text))
              (emit other (index-references other)))))))
    out))

(defun workspace-symbols (session params)
  (let ((query (text-field params "query")) (out (js:array)))
    (check-features session)
    (let ((*lint-session* session) (*lint-index* (ensure-index session)))
      (loop for doc being the hash-values of (session-documents session) do
        (checkpoint)
        (dolist (item (document-definitions doc))
          (let ((name (binding-name item)) (owner (source-owner (binding-owner item))))
            (when (and owner
                       (or (search query name :test #'char-equal)
                           (and (find #\: query)
                                (search query (concatenate 'string owner ":" name) :test #'char-equal)))
                       (usable-definition-p item))
              (let ((entry (js:object "name" name "kind" (symbol-kind-number (binding-kind item))
                                      "location" (location session item))))
                (unless (eq (binding-kind item) :namespace)
                  (js:define-data-property entry "containerName" owner))
                (js:invoke out "push" entry)))))))
    out))
