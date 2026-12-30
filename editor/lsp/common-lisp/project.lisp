;;;; Optional project information. The standalone LSP skips application
;;;; startup. Treat absent ASDF and module metadata as unknown on every host.
(in-package #:miricl-lsp)

;; Only consult absolute guest filenames recorded on live definitions.
;; Never turn a buffer URI, package or system name into a file to open.
(defvar *source-probes* nil)
(defvar *lint-session* nil)
(defstruct indexed-source stamp signatures size)

(defun clear-source-cache (session)
  (clrhash (session-sources session))
  (setf (session-source-size session) 0))

(defun guest-source-path-p (file)
  (and (stringp file) (<= 4 (length file) 1024) (char= (char file 0) #\/)
       (not (find-if (lambda (c) (or (< (char-code c) 32) (find c ":*?[]\\"))) file))
       (not (search "/../" file)) (not (search "/./" file)) (not (search "//" file))
       (let ((dot (position #\. file :from-end t)))
         (and dot (member (subseq file dot) '(".lisp" ".cl" ".lsp") :test #'string-equal)))))

(defun scan-definition-source (file stamp)
  (with-open-file (stream file :if-does-not-exist nil)
    (when stream
      (let ((size (file-length stream)))
        (when (and size (<= 0 size) (< size array-dimension-limit))
          (let* ((text (make-string size)) (end (read-sequence text stream))
                 (doc (snapshot file 0 (if (= size end) text (subseq text 0 end)))))
            (analyze-document doc)
            (make-indexed-source
             :stamp stamp :size size
             :signatures (unless (or (document-problems doc) (document-barrier doc))
                           (document-signatures doc)))))))))

(defun source-document (session file)
  ;; A guest filename under --directory or a browser mount need not
  ;; resemble the host URI. Prefer the client's exact spelling.
  (when (and session (stringp file))
    (let* ((file (recorded-source-path session file))
           (mapped (project-file-uri session file)) (docs (session-documents session)))
      (cond (mapped (gethash mapped docs))
            ;; A literal # or % belongs to the guest filename. Only a
            ;; provider can map it without guessing an escape or fragment.
            ((and (guest-source-path-p file) (not (find #\# file)) (not (find #\% file)))
             (let ((uri (concatenate 'string "file://" file)))
               (or (gethash uri docs)
                   (gethash (js:from-js (js:call (js:global "encodeURI") uri)) docs))))))))

(defun definition-source-index (session file)
  (let* ((cache (session-sources session)) (old (gethash file cache)))
    ;; An edit can remove the very name we are looking up. Suppress stale
    ;; live signatures even when no replacement binding was indexed.
    (when (source-document session file)
      (return-from definition-source-index :open))
    (unless (guest-source-path-p file) (return-from definition-source-index nil))
    (let ((stamp (ignore-errors (file-write-date file))))
      (when (and stamp old (eql stamp (indexed-source-stamp old)))
        (return-from definition-source-index old))
      (when old
        (decf (session-source-size session) (indexed-source-size old))
        (remhash file cache))
      (when stamp
        (let ((entry (ignore-errors (scan-definition-source file stamp))))
          (unless entry (return-from definition-source-index :unknown))
          ;; Charge the input size even though we retain only signatures.
          (when (or (> (+ (session-source-size session) (indexed-source-size entry)) +source-cache-limit+)
                    (>= (hash-table-count cache) 256))
            (clear-source-cache session))
          (incf (session-source-size session) (indexed-source-size entry))
          (setf (gethash file cache) entry))))))

(defun installed-operator (owner name)
  (let* ((package (source-package owner)) (symbol (and package (find-symbol name package))))
    ;; A buffer can shadow a symbol still inherited in the running image.
    (and symbol (eq (symbol-package symbol) package) (fboundp symbol) symbol)))

(defun installed-binding (item name)
  (let ((owner (binding-owner item)))
    (if (and (setter-spelling-p (binding-name item)) (setter-spelling-p name))
        (let* ((package (source-package owner))
               (symbol (and package (find-symbol (subseq name 6 (1- (length name))) package)))
               (target (and symbol (list 'setf symbol))))
          (and target (eq (symbol-package symbol) package) (fboundp target) target))
        (installed-operator owner name))))

(defun current-binding-p (item name &optional (live (installed-binding item name)))
  ;; A global definition can be replaced without editing any buffer. The
  ;; debugger obtains coordinates from the current function object. A
  ;; replacement with no coordinates does not inherit the previous site.
  (cond ((not (member (binding-kind item) '(:function :macro))) t)
        ((null live) (not (binding-installed item)))
        (t
         (setf (binding-installed item) t)
         (let* ((site (miricl-debugger:definition-source live))
                (file (getf site :source))
                (uri (document-uri (binding-document item))))
           (and file (eq (getf site :language) :common-lisp)
                (or (equal file uri)
                    (eq (binding-document item) (source-document *lint-session* file))))))))

(defun source-hides-live-p (function)
  ;; A removed declaration must not reappear through live hover or
  ;; signature fallback while its source is indexed on this connection.
  (when *lint-session*
    (let ((site (miricl-debugger:definition-source function)))
      (and (eq (getf site :language) :common-lisp)
           (source-document *lint-session* (getf site :source))))))

(defun verified-live-definition (session item)
  ;; Debug coordinates can outlive an edit to the saved file. Use the
  ;; current function object to identify the file, then locate exactly
  ;; one declaration in its current text without loading or indexing it.
  (when (member (binding-kind item) '(:function :macro))
    (let* ((name (binding-name item))
           (operator (installed-binding item name))
           (function (and operator (fdefinition operator)))
           (site (and (functionp function) (miricl-debugger:definition-source function)))
           (doc (and (eq (getf site :language) :common-lisp)
                     (verified-source-document session (getf site :source))))
           (match nil))
      (when (and doc (not (document-barrier doc)))
        (dolist (candidate (document-definitions doc))
          (checkpoint)
          (when (and (member (binding-kind candidate) '(:function :macro))
                     (equal (binding-owner item) (binding-owner candidate))
                     (equal name (canonical-name (binding-context candidate) candidate))
                     (not (equal (operator-name (binding-form candidate)) "define-compiler-macro")))
            (let ((parameters (third (parts (binding-form candidate)))))
              (unless (and (not match) (eq (binding-kind item) (binding-kind candidate))
                           parameters (eq (node-kind parameters) :list))
                (return-from verified-live-definition nil)))
            (setf match candidate)))
        (when (and match (fboundp operator) (eq function (fdefinition operator))) match)))))

(defun loaded-signature (session symbol function)
  (let* ((site (miricl-debugger:definition-source function))
         (file (recorded-source-path session (getf site :source))))
    (when (and (eq (getf site :language) :common-lisp) (stringp file))
      ;; One freshness check per supplying file in this request, including
      ;; negative results.
      (unless *source-probes* (setf *source-probes* (make-hash-table :test 'equal)))
      (multiple-value-bind (entry seen) (gethash file *source-probes*)
        (unless seen
          (checkpoint)
          (setf entry (definition-source-index session file) (gethash file *source-probes*) entry))
        ;; A readable but unrecognized or edited-away definition supplies
        ;; no signature. Fall back to the live function only without source.
        (when entry
          (let ((table (and (indexed-source-p entry) (indexed-source-signatures entry))))
            (values (when table
                      (gethash (cons (package-name (symbol-package symbol)) (symbol-name symbol)) table))
                    t)))))))

;; The explicit package spelling is useful even in a fresh server where
;; neither ASDF nor the optional JS binding generator is installed.
(defun project-operator (doc form)
  (let ((text (atom-text (first (parts form)))))
    (when (and text (eq (node-kind form) :list))
      (let ((context (context-at doc (node-start form))))
        (multiple-value-bind (owner name) (resolve-name context text)
          (unless owner
            (let* ((package (source-package (context-namespace context)))
                   (symbol (and package (find-symbol name package)))
                   (home (and symbol (symbol-package symbol))))
              (when home (setf owner (package-name home)))))
          (cond ((member owner '("ASDF" "ASDF/INTERFACE" "ASDF/PARSE-DEFSYSTEM") :test #'equal)
                 (values name :asdf))
                ((equal owner "MIRICL-JS") (values name :js))))))))

(defun system-form-p (doc form)
  (multiple-value-bind (name owner) (project-operator doc form)
    (and (eq owner :asdf) (equal name "DEFSYSTEM"))))

(defun literal-items-p (items)
  ;; A dispatch reader may return any number of objects. A dot can
  ;; change the length of the list. Neither permits counting arguments.
  (loop for node in items always
    (and (member (node-kind node) '(:atom :list :string))
         (not (equal (atom-text node) ".")))))

(defun project-string (node)
  ;; SOURCE-STRING bounds its decoding work. A prefix cannot establish
  ;; equality between names or the absence of an export.
  (when (and node (eq (node-kind node) :string) (<= (length (node-text node)) 1026))
    (source-string node)))

(defun project-name (doc node)
  ;; ASDF and JS use exact strings and lowercase symbol names.
  (or (project-string node)
      (let ((text (atom-text node)))
        (when (and text (<= (length text) 1024))
          (string-downcase (package-designator node (context-at doc (node-start node))))))))

;; One index per registry lookup in a diagnostic request. Retain only
;; the answer for each referenced export in the document observations.
(defvar *project-probes* nil)

(defun registered-exports (module system)
  (when (eq system :default)
    (unless (boundp 'js:*default-system*) (return-from registered-exports))
    (setf system js:*default-system*))
  ;; Never coerce an ASDF object or inspect a namespace. Even requesting
  ;; a descriptor could trigger a proxy trap. JS:EXPORTS reads keys only.
  (when (or (symbolp system) (stringp system))
    (let ((names (handler-case (js:exports module :system system)
                   (error () (return-from registered-exports))))
          (table (make-hash-table :test 'equal)))
      (dolist (name names table)
        (setf (gethash name table) t)))))

(defun project-export-state (module system name)
  (unless *project-probes* (setf *project-probes* (make-hash-table :test 'equal)))
  (let ((key (cons module system)))
    (multiple-value-bind (table seen) (gethash key *project-probes*)
      (unless seen
        (checkpoint)
        (setf table (registered-exports module system) (gethash key *project-probes*) table))
      (when table (if (gethash name table) :present :missing)))))

(defun literal-module-system (doc site binding)
  ;; DEFINE-IMPORT receives syntax. MODULE-EXPORT evaluates :SYSTEM.
  (let* ((quoted (and (not binding) (eq (node-kind site) :quoted) (quoted-literal doc site)))
         (node (or quoted site)))
    (cond ((lint-empty-list-p node) nil)
          ((or binding quoted (eq (node-kind node) :string) (eql 0 (position #\: (atom-text node))))
           (or (project-name doc node) :unknown))
          (t :unknown))))

(defun lint-project-call (doc owner name args top-level-p)
  (let ((binding (equal name "DEFINE-IMPORT")))
    (unless (and (equal owner "MIRICL-JS") (or binding (equal name "MODULE-EXPORT")))
      (return-from lint-project-call))
    (let* ((pair (if binding (lint-list-items (second args)) args))
           (module (project-string (first pair))) (export (project-string (second pair)))
           (system nil) (flag nil))
      (unless (and module export (or (not binding) (and (fourth args) (not (cddr pair)))))
        (return-from lint-project-call))
      ;; The leftmost value wins. A computed key might itself be :SYSTEM.
      (loop for (key value) on (if binding (nthcdr 4 args) (cddr args)) by #'cddr
            for text = (atom-text key) do
        (cond ((not value) (return-from lint-project-call))
              ((string-equal text ":system") (unless system (setf system value)))
              ((and binding (string-equal text ":module")) (unless flag (setf flag value)))
              ((not (string-equal text ":allow-other-keys")) (return-from lint-project-call))))
      ;; Without an explicit system, imports default to host services.
      ;; Inside a function or binding form the dynamic default is unknown.
      (when (or system (and top-level-p (or (not binding) (and flag (not (lint-empty-list-p flag))))))
        (let ((scope (if system (literal-module-system doc system binding) :default)))
          (when (and (not (eq scope :unknown))
                     (eq (observed-value (list :exports module scope export)) :missing))
            (lint-finding (second pair) "js-missing-export"
                          (format nil "Registered JavaScript module ~S has no export ~S." module export))))))))

(defun lint-system-dependency (doc entry owner)
  ;; These are the exact dependency combinators in ASDF's
  ;; PARSE-DEPENDENCY-DEF. Leave unfamiliar combinators alone.
  (let* ((items (parts entry)) (key (atom-text (first items)))
         (arity (cond ((string-equal key ":require") 2)
                      ((or (string-equal key ":version") (string-equal key ":feature")) 3))))
    (when (and arity (eq (node-kind entry) :list) (literal-items-p items))
      (cond ((/= (length items) arity)
             (lint-finding entry "asdf-dependency"
                           (format nil "~A requires ~D argument~:P." key (1- arity))))
            ;; The feature can change before ASDF builds its graph.
            ((string-equal key ":feature") (lint-system-dependency doc (third items) nil))
            ((string-equal key ":version") (setf entry (second items)))))
    (when (and owner (equal owner (project-name doc entry)))
      (lint-finding entry "asdf-self-dependency" (format nil "~S lists itself in :depends-on." owner)))))

(defun miricl-system-p (options)
  (loop for (key value) on options by #'cddr
        when (string-equal (atom-text key) ":class")
          return (string-equal (or (source-string value) (atom-text value)) "miricl-asdf:system")))

(defun plain-keyword-p (node)
  (let ((text (atom-text node)))
    (and text (plusp (length text)) (char= (char text 0) #\:)
         (not (find #\| text)) (not (find #\\ text)))))

(defun module-declaration (entry tools)
  ;; Match compatibility/js-modules.lisp. Only literal strings and
  ;; keyword options are evidence. In particular #. never runs here.
  (let* ((items (if (eq (node-kind entry) :list) (parts entry) (list entry)))
         (name (source-string (first items))) (version (source-string (second items)))
         (rest (if version (cddr items) (cdr items))))
    (when (literal-items-p items)
      (cond ((or (not name) (zerop (length name)) (and version (zerop (length version)))
                 (and tools (or rest (not version))) (and rest (/= (length rest) 2)))
             (values nil :invalid))
            ((not rest) name)
            ((string-equal (atom-text (first rest)) ":private")
             (let* ((value (second rest)) (text (atom-text value)))
               (cond ((member text '("t" "cl:t" "common-lisp:t") :test #'string-equal) (values name t))
                     ((or (and text (member text '("nil" "cl:nil" "common-lisp:nil") :test #'string-equal))
                          (and (eq (node-kind value) :list) (null (parts value)))) name)
                     ((or (not text) (plain-keyword-p value)) (values nil :invalid)))))
            ((plain-keyword-p (first rest)) (values nil :invalid))))))

(defun unconditional-component-p (options)
  (loop for (key) on options by #'cddr
        always (and (plain-keyword-p key) (not (string-equal (atom-text key) ":if-feature")))))

(defun lint-components (doc entries)
  ;; Each module has its own sibling names. Restrict the check to
  ;; literal, unconditional definitions of familiar classes.
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (entry entries)
      (let* ((items (parts entry)) (type (atom-text (first items))) (site (second items))
             (options (cddr items)))
        (cond ((eq (node-kind entry) :string)
               (lint-finding entry "asdf-component" "Expected a component type and name in a list."))
              ((not (and (member type '(":module" ":file" ":cl-source-file" ":static-file")
                                 :test #'string-equal)
                         (literal-items-p items) (unconditional-component-p options))) nil)
              ((not site)
               (lint-finding entry "asdf-component" (format nil "~A requires a component name." type)))
              (t
               (let ((name (project-name doc site)))
                 (when name
                   (when (gethash name seen)
                     (lint-finding site "asdf-duplicate-component"
                                   (format nil "Duplicate component ~S in this module." name)))
                   (setf (gethash name seen) t))
                 (lint-component-options doc name options nil t))))))))

(defun lint-component-options (doc owner options miricl standard)
  (loop for (key value) on options by #'cddr
        for name = (atom-text key)
        for tools = (string-equal name ":js-build-tools")
        for javascript = (and miricl (or tools (string-equal name ":npm-depends-on")))
        for components = (and standard (string-equal name ":components"))
        when (or components javascript (and (not value) standard)
                 (member name '(":depends-on" ":defsystem-depends-on") :test #'string-equal)) do
    (cond ((not value)
           (when (and standard (plain-keyword-p key))
             (lint-finding key "asdf-component" (format nil "Missing value for ~A." name))))
          ((eq (node-kind value) :string)
           (lint-finding value (if components "asdf-component" "asdf-dependency")
                         (format nil "~A expects a list." name)))
          ((not (and (eq (node-kind value) :list) (literal-items-p (parts value)))) nil)
          (components (lint-components doc (parts value)))
          (javascript
           (dolist (entry (parts value))
             (when (eq :invalid (nth-value 1 (module-declaration entry tools)))
               (lint-finding entry "asdf-js-dependency"
                 (if tools "Expected a tool name and version as a pair of strings."
                     "Expected a module name, optional version string and optional :private flag.")))))
          (t
           (let ((self (and standard (string-equal name ":depends-on") owner)))
             (dolist (entry (parts value))
               (lint-system-dependency doc entry self)))))))

(defun lint-system (doc form)
  (let* ((site (second (parts form))) (options (cddr (parts form))))
    (when (and (system-form-p doc form) (literal-items-p (rest (parts form))))
      (if (not site)
          (lint-finding form "asdf-system" "DEFSYSTEM requires a system name.")
          (let* ((miricl (miricl-system-p options))
                 (standard (and (unconditional-component-p options)
                                (or miricl (loop for (key) on options by #'cddr
                                                 never (string-equal (atom-text key) ":class"))))))
            (lint-component-options doc (project-name doc site) options miricl standard))))))

;; Only build this small index for string completion. A changed buffer
;; gets a new document and closing it drops just its contribution.
(defun project-declarations (doc)
  (or (document-project doc)
      (let ((systems nil) (modules nil))
        (dolist (form (document-forms doc))
          (when (and (document-barrier doc) (>= (node-start form) (document-barrier doc))) (return))
          (when (and (search "defsystem" (or (operator-name form) "")) (system-form-p doc form))
            (let* ((site (second (parts form))) (options (cddr (parts form)))
                   (system (or (source-string site)
                               (and (atom-text site)
                                    (string-downcase (package-designator site (context-at doc (node-start site))))))))
              (when (and system (literal-items-p options))
                (push system systems)
                (when (miricl-system-p options)
                  (loop for (key value) on options by #'cddr
                        when (and (string-equal (atom-text key) ":npm-depends-on")
                                  value (eq (node-kind value) :list) (literal-items-p (parts value))) do
                    (dolist (entry (parts value))
                      (multiple-value-bind (module private) (module-declaration entry nil)
                        (when module (push (list system module private) modules))))))))))
        (setf (document-project doc) (cons systems modules)))))

(defun map-project-names (session kind system module offer)
  (flet ((registered (names)
           (loop for name in names do (funcall offer name))))
    (case kind
      (:export
       ;; JS:EXPORTS reads only registry keys. Even a property descriptor
       ;; query could trigger a Proxy trap on a live namespace.
       (when module (registered (ignore-errors (js:exports module :system system))))
       (return-from map-project-names))
      (:module (registered (js:modules :system system)))
      (:system
       ;; ASDF:REGISTERED-SYSTEMS also calls the generic COMPONENT-NAME on
       ;; each object. Consult the existing name keys directly instead.
       (let* ((package (source-package "ASDF/SYSTEM-REGISTRY"))
              (symbol (and package (find-symbol "*REGISTERED-SYSTEMS*" package)))
              (table (and symbol (boundp symbol) (symbol-value symbol))))
         (when (hash-table-p table)
           (loop for name being the hash-keys of table do (funcall offer name)))))))
  (loop for doc being the hash-values of (session-documents session) do
    (checkpoint)
    (ensure-analyzed doc)
    (let ((declarations (project-declarations doc)))
      (if (eq kind :system)
          (mapc offer (car declarations))
          (loop for (owner name private) in (cdr declarations)
                when (if system (equal system owner) (not private)) do (funcall offer name))))))

(defun dependency-position (doc path)
  ;; Walk through only the name slots of known dependency combinations.
  ;; A string in a component, feature test or version is unrelated.
  (loop with kind = nil
        for (site form outer) on path while outer
        for items = (parts form)
        do (cond ((system-form-p doc outer)
                  (return
                    (loop for (key value) on (cddr (parts outer)) by #'cddr when (eq value form)
                          return (let ((key (atom-text key)))
                                   (cond ((and (not (eq kind :module))
                                               (member key '(":depends-on" ":defsystem-depends-on" ":weakly-depends-on")
                                                       :test #'string-equal)) :system)
                                         ((and (not (eq kind :system)) (string-equal key ":npm-depends-on"))
                                          :module))))))
                 ((and (not (eq kind :module))
                       (or (and (eq site (second items)) (string-equal (atom-text (first items)) ":version"))
                           (and (eq site (third items)) (string-equal (atom-text (first items)) ":feature"))))
                  (setf kind :system))
                 ((and (not kind) (eq site (first items))) (setf kind :module))
                 (t (return)))))

(defun js-completion-target (doc op args site)
  (let* ((binding (equal op "DEFINE-IMPORT"))
         (pair (or binding (member op '("MODULE-EXPORT" "DESCRIBE-EXPORT") :test #'equal)))
         (path (member op '("MEMBERS" "DESCRIBE-PATH") :test #'equal))
         (strings (if binding (parts (second args)) args))
         (options (cond (binding (nthcdr 4 args)) (pair (cddr args))
                        (path (last (cdr args) 2)) (t (cdr args))))
         (system (unless (equal op "REQUIRE-MODULE") js:*default-system*)))
    (unless (or pair path (member op '("MODULE" "EXPORTS" "REQUIRE-MODULE" "DEFINE-MODULE") :test #'equal))
      (return-from js-completion-target nil))
    ;; DEFINE-IMPORT with neither option names a host service.
    (when (and binding (not (loop for (key value) on options by #'cddr
                                  thereis (or (string-equal (atom-text key) ":system")
                                              (and (string-equal (atom-text key) ":module")
                                                   (string-equal (atom-text value) "t"))))))
      (return-from js-completion-target nil))
    (loop for (key value) on options by #'cddr when (string-equal (atom-text key) ":system") do
      (when (eq site value) (return-from js-completion-target :system))
      (let ((text (atom-text value)) (quoted (quoted-literal doc value)))
        (setf system
              (cond ((source-string value))
                    ((and text (string-equal text "nil")) nil)
                    ((eql (position #\: text) 0)
                     (string-downcase (package-designator value (context-at doc (node-start value)))))
                    ((and (atom-text quoted) (not (string-equal (atom-text quoted) "nil")))
                     (string-downcase (package-designator quoted (context-at doc (node-start quoted)))))
                    (t (return-from js-completion-target nil)))))
      (return))
    ;; Coercing live system objects could call user-defined methods.
    (when (and system (symbolp system)) (setf system (string-downcase system)))
    (when (or (null system) (stringp system))
      (cond ((eq site (first strings)) (values :module system))
            ((and (or pair path) (eq site (second strings)))
             (values :export system (source-string (first strings))))))))

(defun registered-namespace (value)
  ;; A new JS wrapper need not be EQ to a previous one. Compare the
  ;; namespace objects themselves, without enumerating their properties.
  ;; Do this on demand so SETQ and module replacement take effect at once.
  (when (js:valuep value)
    (let ((scope js:*default-system*))
      (when (and scope (symbolp scope)) (setf scope (string-downcase scope)))
      (dolist (system (if (stringp scope) (list scope nil) '(nil)))
        (loop for name in (js:modules :system system) do
          (checkpoint)
          (when (ignore-errors (js:strict-equal value (js:module name :system system)))
            (return-from registered-namespace (values :export system name))))))))

(defun module-initializer (session doc path receiver)
  ;; Only follow an initializer into the first body form, before any
  ;; intervening code could have assigned the variable. In LET* later
  ;; initializers can already see (and change) earlier bindings.
  (let* ((outer (third path)) (bindings (parts (second (parts outer))))
         (package (context-namespace (context-at doc (node-start receiver))))
         (*lint-index* (ensure-index session))
         (id (resolve-token package (atom-text receiver))))
    (declare (special *lint-index*))
    (when (and id (eq (second path) (third (parts outer))))
      (cond ((standard-call-p session doc path outer "LET*")
             (setf bindings (last bindings)))
            ((not (standard-call-p session doc path outer "LET"))
             (return-from module-initializer nil)))
      (loop for spec in bindings
            for name = (atom-text (first (parts spec)))
            when (and name (null (cddr (parts spec))) (equal id (resolve-token package name)))
              return (second (parts spec))))))

(defun module-receiver (session doc path receiver)
  (when (atom-text receiver)
    (unless (third path)
      (return-from module-receiver
        (registered-namespace (live-variable-value session doc receiver))))
    (setf receiver (module-initializer session doc path receiver)))
  (multiple-value-bind (op owner) (project-operator doc receiver)
    (when (and (eq owner :js) (member op '("MODULE" "REQUIRE-MODULE") :test #'equal))
      (let* ((args (rest (parts receiver))) (module (source-string (first args))))
        (when module
          (multiple-value-bind (kind system) (js-completion-target doc op args (first args))
            (when (eq kind :module) (values :export system module))))))))

(defun project-completion-target (session doc path)
  (let* ((site (first path)) (form (second path)) (outer (third path))
         (args (rest (parts form))))
    (multiple-value-bind (op owner) (project-operator doc form)
      (cond ((and (eq owner :asdf) (eq site (first args))
                  (member op '("FIND-SYSTEM" "LOAD-SYSTEM" "REQUIRE-SYSTEM" "TEST-SYSTEM" "COMPILE-SYSTEM")
                          :test #'equal)) :system)
            ((and (eq owner :js) (eq site (second args))
                  (member op '("PROPERTY" "REF" "INVOKE" "START-INVOKE" "AWAIT-INVOKE")
                          :test #'equal))
             (module-receiver session doc path (first args)))
            ((eq owner :js) (js-completion-target doc op args site))
            (t
             (when (and outer (eq form (third (parts outer))))
               (multiple-value-bind (name package) (project-operator doc outer)
                 (when (and (eq package :js) (equal name "DEFINE-IMPORT"))
                   (return-from project-completion-target
                     (js-completion-target doc name (rest (parts outer)) site)))))
             (dependency-position doc path))))))

(defun project-completions (session doc point path)
  (let* ((site (first path)) (start (1+ (node-start site)))
         (end (- (node-end site) (if (node-incomplete site) 0 1)))
         (text (document-text doc)))
    (unless (and (or (null (document-barrier doc)) (< point (document-barrier doc)))
                 (<= start point end) (<= (- end start) 1024)
                 (not (position #\Newline text :start start :end end))
                 (not (position #\Return text :start start :end end)))
      (return-from project-completions js:+null+))
    (multiple-value-bind (kind system module) (project-completion-target session doc path)
      (unless kind (return-from project-completions js:+null+))
      (let ((prefix (subseq text start point)) (range (span session doc start end))
            (seen (make-hash-table :test 'equal)) (items (js:array)) (more nil))
        (flet ((offer (name)
                 (when (and (stringp name) (<= (length prefix) (length name) 1024) (plusp (length name))
                            (string= prefix name :end2 (length prefix))
                            (not (gethash name seen))
                            (not (find-if (lambda (c) (< (char-code c) 32)) name)))
                   (when (>= (hash-table-count seen) 256)
                     (setf more t)
                     (throw 'enough nil))
                   (setf (gethash name seen) t)
                   (let ((insert (with-output-to-string (out)
                                   (loop for c across name do
                                     (when (find c "\\\"") (write-char #\\ out))
                                     (write-char c out))
                                   (when (node-incomplete site) (write-char #\" out)))))
                     (js:invoke items "push"
                                (js:object "label" name "kind" (if (eq kind :export) 6 9)
                                           "textEdit" (js:object "range" range "newText" insert)))))))
          (catch 'enough (map-project-names session kind system module #'offer)))
        (if (plusp (hash-table-count seen))
            (js:object "isIncomplete" more "items" items)
            js:+null+)))))
