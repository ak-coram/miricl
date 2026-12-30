;;;; Clojure queries over the current project and client snapshots.
(in-package #:miricl-lsp)

(defun location (session binding)
  (let ((doc (binding-document binding)) (node (binding-site binding)))
    (js:object "uri" (document-uri doc)
               "range" (span session doc (node-start node) (node-end node)))))

(defun symbol-kind-number (kind)
  (case kind (:namespace 3) (:class 5) (:method 6) ((:function :macro) 12)
        (:constant 14) (t 13)))

(defun symbols (session doc)
  (let ((results (js:array)))
    (dolist (item (document-definitions doc) results)
      (checkpoint)
      (let* ((site (binding-site item)) (form (binding-form item))
             (entry (js:object "name" (binding-name item)
                               "kind" (symbol-kind-number (binding-kind item)))))
        (if (session-hierarchy session)
            (progn
              (js:define-data-property entry "range" (span session doc (node-start form) (node-end form)))
              (js:define-data-property entry "selectionRange" (span session doc (node-start site) (node-end site))))
            (js:define-data-property entry "location" (location session item)))
        (js:invoke results "push" entry)))))

(defun diagnostics (session doc)
  (ensure-analyzed doc)
  (when (null (document-problems doc))
    (checkpoint)
    (return-from diagnostics
      (or (and (document-lint doc) (not (dependencies-changed-p session doc))
               (document-lint doc))
          (setf (document-lint doc) (analyze-clojure-lints session doc)))))
  (let ((results (js:array)))
    (loop for (start end message) in (document-problems doc) do
      (checkpoint)
      (js:invoke results "push"
                 (js:object "range" (span session doc start end) "severity" 1
                            "source" "miriclj" "message" message)))
    results))

(defun map-definitions (session doc callback)
  (when doc (dolist (item (document-definitions doc)) (funcall callback item)))
  (maphash (lambda (uri other)
             (declare (ignore uri))
             (unless (eq doc other)
               (checkpoint)
               (ensure-analyzed other)
               (unless (document-problems other)
                 (dolist (item (document-definitions other)) (funcall callback item)))))
           (session-documents session)))

(defun workspace-symbols (session params)
  (let ((query (text-field params "query")) (result (js:array)))
    (map-definitions session nil
      (lambda (item)
        (checkpoint)
        (let ((name (binding-name item)) (owner (binding-owner item)) (kind (binding-kind item)))
          (when (or (search query name :test #'char-equal)
                    (search query (miriclj::qualified-name owner name) :test #'char-equal))
            (let ((symbol (js:object "name" name "kind" (symbol-kind-number kind)
                                     "location" (location session item))))
              (unless (eq kind :namespace) (js:define-data-property symbol "containerName" owner))
              (js:invoke result "push" symbol))))))
    result))

(defun public-var-file (session var)
  (when var
    (let ((fields (miriclj.editor:stored-var-meta var 1024)))
      (unless (miriclj::truthy-p (gethash "private" fields))
        (recorded-source-path session (gethash "file" fields)
                              (miriclj::truthy-p (gethash "miriclj/editor-file" fields)))))))

(defun unshadowed-live-binding (session context spelling &optional key)
  ;; A renamed or emptied buffer no longer supplies the old namespace,
  ;; but still takes precedence over the Var recorded at that URI.
  ;; A wildcard import can rename a Var. In that case the source
  ;; spelling alone cannot identify its entry in the live registry.
  (let* ((resolved (and key (miriclj::find-var (miriclj::qualified-name (car key) (cdr key)))))
         (item (if resolved (var-binding resolved context) (live-binding context spelling)))
         (owner (and item (binding-owner item)))
         (var (or resolved (and owner (miriclj::find-var (miriclj::qualified-name owner (binding-name item))))))
         (file (public-var-file session var)))
    (unless (and (guest-source-path-p file)
                 (gethash (namespace-source-uri session file) (session-documents session)))
      item)))

(defun binding-at (session doc point path node)
  (let* ((context (context-at doc point)) (spelling (atom-text node))
         (site (occurrence-at session doc node)) (key (and site (occurrence-key site))))
    (cond
      ((integerp key)
       ;; Keep the parameter names recovered by completion, but only
       ;; from the declaration actually selected by the semantic walk.
       (or (find key (local-bindings doc point path)
                 :key (lambda (binding) (node-start (binding-site binding))))
           (let ((decl (gethash key (reference-index-positions (document-occurrences doc)))))
             (when decl
               (make-binding :name spelling :local t :document doc :kind :variable
                             :site (make-node :begin (occurrence-name-start decl)
                                              :finish (occurrence-end decl)))))))
      ((and site (eq (occurrence-role site) :declaration))
       (or (find node (document-definitions doc) :key #'binding-site)
           (source-binding session doc (car key) (cdr key))))
      ((and key (eq (car key) :namespace))
       (let ((provider (gethash (cdr key) (open-namespaces session))))
         (when (and provider (not (eq provider :ambiguous)) (not (document-problems provider)))
           (find (cdr key) (document-definitions provider) :test #'equal
                 :key (lambda (item) (when (eq (binding-kind item) :namespace) (binding-name item)))))))
      (key
       (or (source-binding session doc (car key) (cdr key))
           (unshadowed-live-binding session context spelling (when (context-refer-all context) key))))
      ;; Incomplete forms still need local signature help while typing.
      ;; Never substitute a live Var for a hidden project definition.
      (t
       (multiple-value-bind (owner name) (resolve-name context spelling)
         (or (when (document-problems doc)
               (or (unless owner
                     (find name (local-bindings doc point path) :key #'binding-name :test #'equal))
                   ;; An unfinished caller can still ask about a complete
                   ;; provider, without committing uses for the broken form.
                   (let* ((scope (make-lint-scope :session session :doc doc
                                                  :navigation (make-reference-index)))
                          (target (index-reference scope node :read)))
                     (when (consp target) (source-binding session doc (car target) (cdr target))))))
             (let ((item (unshadowed-live-binding session context spelling)))
               (when (and item (not (gethash (binding-owner item) (open-namespaces session))))
                 item))))))))

(defun completion-kind (kind)
  (case kind (:namespace 9) (:class 7) (:method 2) ((:function :macro) 3)
        (:constant 12) (:keyword 14) (t 6)))

;; In plaintext LSP responses clients can turn every newline into a hard
;; break. Join source-wrapped prose but keep paragraphs, lists and examples.
;; Leave the original DOCUMENTATION string and signature lines intact.
(defun help-text (text limit)
  (let* ((end (min limit (length text)))
         (result (subseq text 0 end)))
    (flet ((prose-line-p (start)
             (and (< start end)
                  (not (member (char result start) '(#\Space #\Tab #\Newline #\Return)))
                  (not (find (char result start) "([;|>"))
                  (not (and (find (char result start) "-*+")
                            (< (1+ start) end) (char= (char result (1+ start)) #\Space)))
                  (not (digit-char-p (char result start))))))
      (loop for start = 0 then (1+ newline)
            for newline = (position #\Newline result :start start)
            while newline
            when (and (prose-line-p start) (prose-line-p (1+ newline)))
              do (setf (char result newline) #\Space)))
    (if (< end (length text)) (concatenate 'string result "...") result)))

;; LSP documentation strings are plain text. Bound repeated material in
;; completion lists and overloaded signatures. Hover carries the longer
;; description of an individual binding.
(defun add-documentation (entry binding budget)
  (let ((text (and binding (binding-doc binding))))
    (when (and text (plusp (length text)) (plusp budget))
      (let ((size (min (length text) budget 2048)))
        (js:define-data-property entry "documentation" (help-text text size))
        (decf budget size))))
  budget)

(defun completion-slot (form point)
  ;; At whitespace, the slot is the gap before the next form. At the
  ;; end of a token it is still that token, including before a delimiter.
  (loop for child in (parts form)
        while (and (<= (node-end child) point) (not (at-point-p child point)))
        count t))

(defun parameter-vector-p (form op vector)
  (let ((args (rest (parts form))))
    (cond ((member op '("fn" "fn*" "bound-fn") :test #'equal)
           (eq vector (if (atom-text (first args)) (second args) (first args))))
          ((member op '("defn" "defn-" "defmacro") :test #'equal)
           (eq vector (first (lint-function-tail (rest args)))))
          ((equal op "defmethod") (eq vector (third args))))))

(defun require-clause-p (clause outer)
  (let ((op (operator-name clause)))
    (or (and (equal op ":require") (equal (operator-name outer) "ns"))
        (and (equal op "require") (null outer)))))

(defun use-clause-p (clause outer)
  (let ((op (operator-name clause)))
    (or (and (equal op ":use") (equal (operator-name outer) "ns"))
        (and (equal op "use") (null outer)))))

(defun completion-context (doc context point containers locals)
  ;; Inspect the enclosing slots only. Incomplete forms participate
  ;; even when the version cannot yet be linted.
  (let* ((form (first containers)) (parent (second containers)) (outer (third containers))
         (slot (completion-slot form point))
         (op (scoped-operator doc context form locals))
         (parent-op (scoped-operator doc context parent locals)))
    (when form
      (case (node-kind form)
        (:list
         (cond ((and (zerop slot) (equal parent-op "ns")) (values :options '(":require" ":use")))
               ((zerop slot)
                (values :call (unless (node-incomplete form) (length (rest (parts form))))))
               ((and (member op '(":require" ":use") :test #'equal) (equal parent-op "ns")) :namespace)
               ((and (= slot 1) (member op '("def" "defonce" "defn" "defn-" "defmacro" "ns") :test #'equal))
                :declaration)
               (t (let ((spec (gethash op *lint-callbacks*)))
                    (when (and spec (= slot (1+ (car spec))))
                      (values :callback (callback-arity spec (nthcdr (1+ slot) (parts form)))))))))
        (:vector
         (cond
           ((or (require-clause-p parent outer) (use-clause-p parent outer))
            (cond ((zerop slot) :namespace)
                  ((oddp slot)
                   (values :options (cond ((use-clause-p parent outer) '(":as" ":only" ":exclude" ":rename"))
                                          ((source-string (first (parts form))) '(":as" ":refer" ":default"))
                                          (t '(":as" ":refer")))))
                  (t :declaration)))
           ((and (use-clause-p outer (fourth containers))
                 (loop for (key value) on (rest (parts parent)) by #'cddr
                       thereis (and (eq form value) (member (atom-text key) '(":only" ":exclude") :test #'equal))))
            (values :refer (atom-text (first (parts parent)))))
           ((and (require-clause-p outer (fourth containers))
                 (loop for (key value) on (rest (parts parent)) by #'cddr
                       thereis (and (eq form value) (equal (atom-text key) ":refer"))))
            (let* ((head (first (parts parent))) (module (source-string head)))
              (if module (values :module-refer module) (values :refer (atom-text head)))))
           ((and (equal parent-op ":refer-clojure") (equal (atom-text (second (parts parent))) ":exclude"))
            (values :refer "clojure.core"))
           ((and (binding-vector-op-p parent-op) (eq form (second (parts parent))) (evenp slot))
            (if (and (plusp slot) (member parent-op '("for" "doseq") :test #'equal))
                (values :options '(":let" ":when" ":while"))
                :declaration))
           ((parameter-vector-p parent parent-op form) (values :options '("&")))))
        (:map
         (cond
           ((and (use-clause-p outer (fourth containers))
                 (loop for (key value) on (rest (parts parent)) by #'cddr
                       thereis (and (eq form value) (equal (atom-text key) ":rename"))))
            (if (evenp slot) (values :refer (atom-text (first (parts parent)))) :declaration))
           ((and (evenp slot) parent (eq (node-kind parent) :vector))
            (let ((op (scoped-operator doc context outer locals)))
              (when (or (parameter-vector-p outer op parent)
                        (and (binding-vector-op-p op) (eq parent (second (parts outer)))
                             (evenp (position form (parts parent)))))
                (values :options '(":keys" ":syms" ":strs" ":as" ":or")))))))))))

(defun map-known-namespaces (session callback)
  (loop for ns being the hash-keys of (open-namespaces session) do (funcall callback ns :namespace))
  (dolist (ns (miricl-threads:without-interrupts
                (loop for name being the hash-keys of miriclj::*namespaces* collect name)))
    (when (and (stringp ns) (not (gethash ns miriclj::*module-specifiers*)))
      (funcall callback ns :namespace))))

(defun completion-exports (session ns hint)
  ;; Primitive core functions can exist without Vars.
  (cond ((or (equal ns "clojure.core") (equal ns "js"))
         :live)
        ((or (gethash ns (open-namespaces session)) (gethash ns miriclj::*namespaces*))
         (required-exports session ns hint))))

(defun referred-pairs (session context)
  (let* ((explicit (context-refers context)) (all (context-refer-all context))
         (owners (when all (refer-all-owners session all))))
    (if owners
        (append explicit
                (loop for name being the hash-keys of owners using (hash-value target)
                      when (consp target) collect (cons name (miriclj::qualified-name (car target) (cdr target)))))
        explicit)))

(defun map-referred-names (session context prefix callback)
  ;; Consult an owner once per query. A blank prefix must not make
  ;; completion read every dependency from the guest filesystem.
  (let ((owners (make-hash-table :test 'equal)) (reads 8))
    (loop for (name . target) in (referred-pairs session context)
          when (and (<= (length prefix) (length name)) (string= prefix name :end2 (length prefix))) do
      (checkpoint)
      (let* ((slash (position #\/ target)) (ns (subseq target 0 slash))
             (key (subseq target (1+ slash))) (module (context-module context ns))
             (exports
               (or (gethash ns owners)
                   (setf (gethash ns owners)
                         (cond (module (or (module-export-index module) :unavailable))
                               ((gethash ns (open-namespaces session))
                                (or (required-exports session ns key) :unavailable))
                               ((and (gethash ns miriclj::*namespaces*) (plusp reads)
                                     (or (plusp (length prefix)) (gethash ns (session-sources session))))
                                (decf reads)
                                (or (completion-exports session ns key) :unavailable))
                               (t :live))))))
        (cond (module
               (when (and (hash-table-p exports) (nth-value 1 (gethash key exports)))
                 (funcall callback name :variable (module-export-binding module key))))
              ((eq exports :live)
               (let* ((var (miriclj::find-var target))
                      (item (if var (var-binding var context t)
                                (live-binding context name))))
                 (cond (item (funcall callback name (binding-kind item) item))
                       ((not var)
                        ;; An explicit refer still introduces a name
                        ;; when its library has no available source.
                        (funcall callback name :variable (make-binding :name key :owner ns :kind :variable))))))
              ((hash-table-p exports)
               (let ((item (gethash key exports)))
                 (when item (funcall callback name (binding-kind item) item)))))))))

(defun completion-signature (item)
  (or (binding-arities item)
      (unless (binding-local item)
        (cond ((binding-form item) (exported-signature item))
              ((and (member (binding-kind item) '(:macro :function))
                    (equal (binding-owner item) "clojure.core"))
               (gethash (binding-name item) *kondo-arities*))))))

(defun completion-detail (item signature)
  (let ((params (binding-params item)) (owner (binding-owner item)))
    (when (or params signature owner)
      (with-output-to-string (out)
        (cond ((binding-local item) (write-string "local" out))
              (owner (write-string owner out) (write-char #\/ out) (write-string (binding-name item) out)))
        (cond (params
               (loop with remaining = 512 for text in params do
                 (when (minusp (decf remaining (length text))) (write-string " ..." out) (return))
                 (write-char #\Space out) (write-string text out)))
              (signature
               (write-string "  arity " out)
               (loop for n in (cdr signature) for i from 0 do
                 (when (plusp i) (write-string ", " out))
                 (when (= i 32) (write-string "..." out) (return))
                 (princ n out))
               (when (car signature)
                 (when (cdr signature) (write-string ", " out))
                 (format out "~D+" (car signature)))))))))

(defun completions (session doc point path)
  (let* ((context (context-at doc point)) (atom (atom-text (first path)))
         (start (if atom (node-start (first path)) point))
         (spelling (subseq (document-text doc) start point))
         (range (span session doc start (if atom (node-end (first path)) point)))
         (containers (if atom (rest path) path))
         (locals (local-bindings doc point path))
         (ns (context-namespace context))
         (seen (make-hash-table :test 'equal)) (items (js:array)) (more nil) (budget 131072) (size 0))
    (when (or (> (length spelling) 1024) (find #\Return atom) (find #\Linefeed atom))
      (return-from completions js:+null+))
    (multiple-value-bind (mode value) (completion-context doc context point containers locals)
      (multiple-value-bind (owner prefix qualifier visibility) (resolve-name context spelling)
        (let ((target (if (member mode '(:refer :module-refer)) value owner))
              (count (and (member mode '(:call :callback)) value)))
          (labels
              ((offer (name kind &optional item)
                 (checkpoint)
                 (when (and (<= (length prefix) (length name) 1024)
                            (string= prefix name :end2 (length prefix))
                            (not (gethash name seen))
                            (not (and (eq mode :callback) (eq kind :macro)))
                            (not (and (eq mode :call) (eq kind :constant) (not visibility)))
                            (not (and item (or (binding-hidden item)
                                               (and (binding-private item) (not (equal ns (binding-owner item))))))))
                   (when (>= size 256)
                     (setf more t)
                     (throw 'enough nil))
                   (incf size)
                   (setf (gethash name seen) t)
                   (let* ((label (concatenate 'string qualifier name))
                          (binding (or item (when (member kind '(:function :macro))
                                              (live-binding context
                                                (if target (miriclj::qualified-name target name) label)))))
                          (sig (and binding (completion-signature binding)))
                          (detail (and binding (completion-detail binding sig)))
                          (entry (js:object "label" label "kind" (completion-kind (if sig :function kind))
                                            "textEdit" (js:object "range" range "newText" label))))
                     (when detail (js:define-data-property entry "detail" detail))
                     ;; A mismatched arity can be fixed by the next edit.
                     ;; Rank it below unknown signatures, never discard it.
                     (when count
                       (js:define-data-property entry "sortText"
                         (concatenate 'string (cond ((not sig) "1") ((accepts-arity-p sig count) "0")
                                                    (t "2")) label)))
                     (setf budget (add-documentation entry binding budget))
                     (js:invoke items "push" entry))))
               (candidate (item)
                 (when item (offer (binding-name item) (binding-kind item) item)))
               (public-names ()
                 (let ((module (if (eq mode :module-refer) target (context-module context target))))
                   (if module (map-module-exports module prefix #'offer)
                       (let ((exports (completion-exports session target prefix)))
                         (cond ((eq exports :live) (map-live-names context target prefix #'offer))
                               (exports (loop for item being the hash-values of exports do (candidate item)))))))))
            (catch 'enough
              (case mode
                (:declaration)
                (:namespace (map-known-namespaces session #'offer))
                (:options (dolist (key value) (offer key :keyword)))
                ((:refer :module-refer)
                 (when (and target (not owner) (not visibility))
                   (dolist (site (parts (first containers)))
                     (unless (eq site (first path)) (setf (gethash (atom-text site) seen) t)))
                   (public-names)))
                (otherwise
                 (cond
                   ((eq visibility :keyword) (map-live-names context nil prefix #'offer t))
                   ((and owner (not (equal owner ns))) (public-names))
                   (t
                    (unless owner (mapc #'candidate locals))
                    (map-definitions session doc
                      (lambda (item)
                        (when (and (equal ns (binding-owner item)) (not (eq (binding-kind item) :namespace)))
                          (candidate item))))
                    (unless owner
                      (map-referred-names session context prefix #'offer)
                      (dolist (alias (append (mapcar #'car (context-aliases context))
                                             (miriclj.editor:local-aliases ns) (context-requires context)))
                        (offer (concatenate 'string alias "/") :namespace)))
                    (map-live-names context owner prefix #'offer))))))))))
    (js:object "isIncomplete" more "items" items)))

(defun module-completions (session doc point path)
  ;; Replace the string body only, including any suffix past the cursor.
  (let* ((node (first path)) (parent (second path))
         (start (1+ (node-start node))) (end (- (node-end node) (if (node-incomplete node) 0 1))))
    (unless (and (<= start point end) (< (- end start) 1024)
                 (not (find-if (lambda (c) (member c '(#\Return #\Newline #\\))) (node-text node)))
                 (or (require-clause-p parent (third path))
                     (and parent (eq (node-kind parent) :vector) (eq node (first (parts parent)))
                          (require-clause-p (third path) (fourth path)))))
      (return-from module-completions js:+null+))
    (let ((prefix (subseq (document-text doc) start point)) (range (span session doc start end))
          (items (js:array)) (size 0) (more nil))
      (dolist (name (ignore-errors (js:modules :system nil)))
        (checkpoint)
        (when (and (<= (length prefix) (length name) 1023) (string= prefix name :end2 (length prefix))
                   (not (find #\" name)) (not (find #\\ name)))
          (when (= size 256) (setf more t) (return))
          (incf size)
          (js:invoke items "push" (js:object "label" name "kind" (completion-kind :namespace)
                                    "textEdit" (js:object "range" range "newText" name)))))
      (js:object "isIncomplete" more "items" items))))

(defun signature-label (spelling params)
  (concatenate 'string spelling " " params))

(defun hover (session doc node spelling item)
  (let ((text (with-output-to-string (out)
                (if (binding-params item)
                    (dolist (args (binding-params item))
                      (write-line (signature-label spelling args) out))
                    (write-line spelling out))
                (format out "~(~A~)" (binding-kind item))
                (when (binding-owner item) (format out " in ~A" (binding-owner item)))
                (let ((help (binding-doc item)))
                  (when help (terpri out) (terpri out)
                        (write-string (help-text help 32768) out))))))
    (js:object "contents" (js:object "kind" "plaintext" "value" text)
               "range" (span session doc (node-start node) (node-end node)))))

(defun signature-help (session doc point path)
  (let* ((form (find :list path :key #'node-kind))
         (head (first (parts form))) (name (atom-text head))
         (items (js:array)) (count 0) (budget 32768))
    (when (and name (< (length name) 1024))
      (let ((binding (binding-at session doc point path head)))
        (dolist (params (and binding (binding-params binding)))
          (when (< count 32)
            (let ((entry (js:object "label" (signature-label name params))))
              (setf budget (add-documentation entry binding budget))
              (js:invoke items "push" entry))
            (incf count)))))
    (if (plusp count) (js:object "signatures" items) js:+null+)))

(defun external-definition (session doc point node)
  ;; Only a resolved occurrence identifies the Var, including referrals
  ;; and aliases. An indexed namespace wins even when it is ambiguous,
  ;; incomplete or no longer contains the old live definition.
  (let* ((site (occurrence-at session doc node)) (key (and site (occurrence-key site))))
    (when (and (consp key) (stringp (car key)))
      (let* ((owner (car key)) (name (cdr key))
             (module (context-module (context-at doc point) owner)))
        (cond (module (module-definition session module nil name))
              ((not (gethash owner (open-namespaces session)))
               (let* ((target (miriclj::qualified-name owner name))
                      (var (miriclj::find-var target))
                      (file (public-var-file session var))
                      (source (and (guest-source-path-p file) (verified-source-document session file)))
                      (item (and source (not (document-incomplete-index source))
                                 (gethash name (open-exports source owner)))))
                 ;; The stored line may have moved. Use the scanner's unique
                 ;; public binding and recheck the Var after guest I/O.
                 (when (and item (not (binding-private item))
                            (eq var (miriclj::find-var target))
                            (equal file (public-var-file session var)))
                   (js:array (location session item))))))))))

(defun reference-query (session doc method point path)
  (let ((name (atom-text (first path))))
    (unless (and name (<= (length name) 1024)) (return-from reference-query js:+null+))
    (let ((item (binding-at session doc point path (first path))))
      (cond ((and (equal method "textDocument/definition")
                  (not (and item (or (binding-site item) (binding-local item))))
                  (not (member (node-kind (first path)) '(:quoted :keyword))))
             (or (external-definition session doc point (first path)) js:+null+))
            ((null item) js:+null+)
            ((equal method "textDocument/hover") (hover session doc (first path) name item))
            ((not (binding-site item)) js:+null+)
            (t (js:array (location session item)))))))

(defun query (session method params)
  (when (equal method "workspace/symbol") (return-from query (workspace-symbols session params)))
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
    (ensure-analyzed doc)
    (cond ((formatting-method-p method) (indent-document session (syntax-view doc) method params))
          ((equal method "textDocument/foldingRange") (folding-ranges session (syntax-view doc)))
          ((equal method "textDocument/selectionRange") (selection-ranges session (syntax-view doc) params))
          ((equal method "textDocument/documentSymbol") (symbols session doc))
          ((equal method "textDocument/diagnostic")
           (js:object "kind" "full" "items" (diagnostics session doc)))
          (t
           (let* ((point (offset session doc (field params "position")))
                  (completing (equal method "textDocument/completion"))
                  (path (path-at doc point)) (node (first path)))
             (cond ((equal method "textDocument/references") (references session doc node nil params))
                   ((equal method "textDocument/documentHighlight") (references session doc node t params))
                   ((and node (eq (node-kind node) :string))
                    (cond (completing (module-completions session doc point path))
                          ((and (equal method "textDocument/definition")
                                (or (require-clause-p (second path) (third path))
                                    (and (second path) (eq (node-kind (second path)) :vector)
                                         (eq node (first (parts (second path))))
                                         (require-clause-p (third path) (fourth path)))))
                           (module-definition session (source-string node) nil nil))
                          (t js:+null+)))
                   ((and node (member (node-kind node) '(:comment :quoted :opaque))) js:+null+)
                   (completing (completions session doc point path))
                   ((equal method "textDocument/signatureHelp") (signature-help session doc point path))
                   (t (reference-query session doc method point path))))))))
