;;;; A package can be declared in one file and extended in many others.
;;;; Collect syntax first. Resolve an operator only when a caller needs it.
(in-package #:miricl-lsp)

(defun environment-change-p (op args)
  ;; Unknown syntax and explicit mutations of the reader or package make
  ;; subsequent spellings unreliable. Never invoke a reader to recover.
  (and op
       (or (member op '("set-macro-character" "set-dispatch-macro-character"
                        "make-dispatch-macro-character" "set-syntax-from-char"
                        "shadow" "shadowing-import" "import" "unintern"
                        "use-package" "unuse-package" "rename-package") :test #'equal)
           (equal "in-readtable" (subseq op (1+ (or (position #\: op :from-end t) -1))))
           (and (member op '("setf" "setq" "push" "pushnew" "pop" "psetf" "psetq") :test #'equal)
                (loop for arg in args
                      thereis (or (member (atom-text arg) '("*readtable*" "*features*" "*package*" "*read-base*"
                                                             "cl:*readtable*" "cl:*features*" "cl:*package*" "cl:*read-base*")
                                          :test #'string-equal)
                                  (equal (operator-name arg) "readtable-case")))))))

(defun record-exports (doc package names context)
  (let* ((tables (document-exports doc))
         (table (or (gethash package tables)
                    (setf (gethash package tables) (make-hash-table :test 'equal)))))
    (loop for site in names for name = (package-designator site context)
          when (and name (< 0 (length name) 1024)) do (setf (gethash name table) t))))

(defun package-context (doc name clauses)
  (let* ((owner (canonical-package name))
         (context (make-context :namespace owner :imports (make-hash-table :test 'equal)))
         (explicit-use nil))
    (labels ((uncertain ()
               (setf (context-uncertain context) t)
               (return-from package-context context))
             (literal (node)
               (let ((value (package-designator node context)))
                 (unless (and value (< 0 (length value) 1024))
                   (uncertain))
                 value)))
      (dolist (clause clauses)
        (let ((key (operator-name clause)) (items (rest (parts clause))))
          (cond ((equal key ":use")
                 (setf explicit-use t)
                 (dolist (item items)
                   (push (canonical-package (literal item)) (context-uses context))))
                ((equal key ":local-nicknames")
                 (dolist (alias items)
                   (push (cons (literal (first (parts alias)))
                               (canonical-package (literal (second (parts alias)))))
                         (context-aliases context))))
                ((equal key ":nicknames")
                 (dolist (item items) (push (literal item) (context-nicknames context))))
                ((member key '(":shadow" ":import-from" ":shadowing-import-from") :test #'equal)
                 (let ((source (if (equal key ":shadow") owner (canonical-package (literal (pop items))))))
                   (dolist (item items)
                     (setf (gethash (literal item) (context-imports context)) source))))
                ((equal key ":export") (record-exports doc owner items context))
                ((not (member key '(":intern" ":size" ":documentation") :test #'equal))
                 (uncertain)))))
      ;; The target's DEFPACKAGE defaults to (:USE :CL). An explicit
      ;; empty :USE must leave this list empty.
      (unless explicit-use (setf (context-uses context) '("COMMON-LISP")))
      context)))

(defun analyze-document (doc)
  (scan-document doc)
  (let* ((context (make-context :namespace (canonical-package "CL-USER")))
         (contexts (make-array 8 :adjustable t :fill-pointer 0))
         (packages (make-hash-table :test 'equal)))
    (vector-push-extend (cons 0 context) contexts)
    (setf (document-exports doc) (make-hash-table :test 'equal))
    (labels ((walk (form)
               (let* ((op (operator-name form)) (args (cdr (parts form))) (site (first args))
                      (kind (definition-kind op)))
                 ;; A feature-selected package may be absent from the editor
                 ;; image. The old package cannot resolve subsequent names.
                 (when (and (or (environment-change-p op args)
                                (and (equal op "in-package") (not site)))
                            (or (not (document-barrier doc)) (< (node-start form) (document-barrier doc))))
                   (setf (document-barrier doc) (node-start form)))
                 (cond
                   ((equal op "progn") (mapc #'walk args))
                   ((equal op "eval-when") (mapc #'walk (rest args)))
                   ((member op '("declaim" "proclaim") :test #'equal)
                    (dolist (spec (if (equal op "declaim") args (list (quoted-literal doc site))))
                      (when (member (operator-name spec) '("ftype" "special") :test #'equal)
                        (loop for target in (if (equal (operator-name spec) "special")
                                                (cdr (parts spec)) (cddr (parts spec)))
                              for text = (atom-text target) when text do
                          (push (list context form spec target) (document-proclamations doc))))))
                   ((equal op "in-package")
                    (let ((name (package-designator site context)))
                      (when (and name (< 0 (length name) 1024))
                        (setf name (canonical-package name)
                              context (or (gethash name packages) (make-context :namespace name)))
                        (vector-push-extend (cons (node-end form) context) contexts))))
                   ((and (equal op "export") (not (cddr args)))
                    (let* ((symbols (quoted-literal doc site)) (package (second args))
                           (owner (cond ((not package) (context-namespace context))
                                        ((or (eq (node-kind package) :string)
                                             (eql 0 (position #\: (atom-text package))))
                                         (package-designator package context))
                                        (t (package-designator (quoted-literal doc package) context)))))
                      (when (and symbols owner (< 0 (length owner) 1024))
                        (record-exports doc (canonical-package owner)
                                        (if (eq (node-kind symbols) :list) (parts symbols) (list symbols))
                                        context))))
                   (kind
                    (let ((entry (definition doc context form op kind)))
                      (when entry
                        (when (eq kind :namespace)
                          (let* ((next (package-context doc (binding-name entry) (cdr args)))
                                 (owner (context-namespace next)))
                            (setf (binding-owner entry) owner (gethash owner packages) next)
                            (when (or (document-problems doc) (document-barrier doc))
                              (setf (context-uncertain next) t))
                            (push next (document-packages doc))))
                        (push entry (document-definitions doc)))))))))
      (loop for region across (document-regions doc) do
        (checkpoint)
        (mapc #'walk (region-forms region))))
    ;; An explicit readtable switch can change even delimiter syntax.
    (when (document-barrier doc)
      (setf (document-problems doc)
            (remove-if (lambda (problem) (>= (first problem) (document-barrier doc)))
                       (document-problems doc))))
    (setf (document-definitions doc) (nreverse (document-definitions doc))
          (document-contexts doc) contexts))
  doc)

(defun reset-analysis (doc)
  (setf (document-problems doc) nil (document-barrier doc) nil
        (document-definitions doc) nil (document-contexts doc) nil (document-exports doc) nil
        (document-regions doc) nil (document-edit doc) nil (document-contributions doc) nil
        (document-dependencies doc) nil (document-packages doc) nil (document-proclamations doc) nil
        (document-lint doc) nil (document-project doc) nil (document-references doc) nil))

(defun detach-declarations (doc)
  ;; Retain just the declaration headers used by completion, classes
  ;; and proclamation checks. Break each node's region back-link to the
  ;; enclosing trees, including comments and unrelated top-level forms.
  (project-declarations doc)
  (dolist (item (document-definitions doc))
    (let ((form (binding-form item)))
      (case (binding-kind item)
        ((:function :macro :method :variable :constant)
         (when (cdddr (parts form))
           (setf (node-children form) (subseq (parts form) 0 3))))
        (:class (setf (node-children form) (list (first (parts form))))))))
  (loop for r across (document-regions doc) do
    (setf (region-forms r) nil (region-comments r) nil (region-conditionals r) nil))
  (setf (document-regions doc) nil))

(defun ensure-analyzed (doc)
  ;; Cancellation can interrupt a move. Retry from the committed text.
  (when (and (document-text doc) (not (document-contexts doc)))
    (let ((done nil))
      (unwind-protect (setf done (analyze-document doc))
        (unless done (reset-analysis doc))))))

(defun check-features (session)
  ;; Compare elements, since a REPL may destructively edit the feature list.
  (let ((key (loop for tail = *features* then (cdr tail)
                   repeat 1024 while (consp tail) when (symbolp (car tail)) collect (car tail))))
    (unless (equal key (session-features session))
      (setf (session-features session) key (session-indexed session) nil)
      (clear-source-cache session)
      (clrhash (session-index session))
      (loop for doc being the hash-values of (session-documents session) do
        (when (and (document-lint doc) (not (document-due doc))) (schedule session doc))
        (reset-analysis doc)))))

(defun withdraw-document (session doc)
  (let ((index (session-index session)))
    (loop for (key . value) in (document-contributions doc) do
      (let ((others (delete value (gethash key index) :count 1)))
        (if others (setf (gethash key index) others) (remhash key index))))))

(defun index-document (index doc)
  ;; A file with many methods for a single generic function contributes
  ;; just one ambiguous entry. Withdrawal is linear in distinct names.
  (let ((entries nil) (seen (make-hash-table :test 'equal)) (includes nil))
    (flet ((add (key value)
             (let ((old (gethash key seen)))
               (cond ((null old)
                      (push (setf (gethash key seen) (cons key value)) entries))
                     ((stringp key) (setf (context-uncertain (cdr old)) t))
                     (t (setf (cdr old) nil))))))
      (dolist (context (document-packages doc))
        (add (context-namespace context) context)
        (dolist (nickname (context-nicknames context))
          (add (cons :nickname nickname) context)))
      (when (document-exports doc)
        (maphash (lambda (owner names) (add (cons :external owner) names)) (document-exports doc)))
      (unless (or (document-problems doc) (document-barrier doc))
        (loop for claim in (document-proclamations doc)
              for (context form spec target) = claim do
          (multiple-value-bind (owner name) (resolve-name context (atom-text target))
            (if (equal (operator-name spec) "special")
                (progn
                  (add (cons :global-value name) t)
                  (add (list* :binding (or owner (context-namespace context)) name) t))
                (add (list* :ftype (or owner (context-namespace context)) name) claim)))))
      (dolist (item (document-definitions doc))
        (when (eq (binding-kind item) :class)
          (let ((shape (index-class item #'add)))
            (when (and shape (eq (shape-kind shape) :structure) (shape-parents shape))
              (push shape includes))))
        (when (eq (binding-kind item) :variable)
          (let ((id (class-source-id (binding-context item) (binding-site item))))
            (when id (add (cons :initializer id) item))))
        (when (member (binding-kind item) '(:function :method :macro :variable :constant))
          (let ((name (nth-value 1 (resolve-name (binding-context item) (binding-name item)))))
            (if (member (binding-kind item) '(:variable :constant))
                (progn
                  (add (cons :global-value name) t)
                  (add (list* :binding (binding-owner item) name) t))
                (add (cons (binding-owner item) name) item)))))
      (when includes (add :includes includes)))
    (loop for (key . value) in entries do (push value (gethash key index)))
    (setf (document-contributions doc) entries)))

(defun ensure-index (session)
  (unless (session-indexed session)
    (loop for doc being the hash-values of (session-documents session)
          when (and (document-text doc) (not (document-contributions doc))) do
      (ensure-analyzed doc)
      (index-document (session-index session) doc)
      (when (and (not (document-version doc)) (document-regions doc)) (detach-declarations doc)))
    (setf (session-indexed session) t))
  (session-index session))

(defvar *lint-index* nil)
(defvar *lint-package* nil)

(defun source-owner (name)
  ;; A global nickname is usable only when unambiguous. Resolve lazily so
  ;; opening or withdrawing a DEFPACKAGE also changes existing callers.
  (let ((entries (gethash (cons :nickname name) *lint-index*)))
    (cond ((not entries) name)
          ((and (first entries) (not (rest entries)) (not (context-uncertain (first entries)))
                (not (gethash name *lint-index*)))
           (context-namespace (first entries))))))

(defun source-facts (id &optional kind)
  ;; IN-PACKAGE may itself have used a nickname. Contributions are keyed
  ;; by source spelling until all packages in the project are known.
  (let* ((package (car id)) (context (first (gethash package *lint-index*)))
         (facts (gethash (if kind (cons kind id) id) *lint-index*)))
    (when context
      (dolist (alias (context-nicknames context))
        (when (equal (source-owner alias) package)
          (let ((key (cons alias (cdr id))))
            (setf facts (append (gethash (if kind (cons kind key) key) *lint-index*) facts))))))
    facts))

(defun known-name-context-p (package owner name)
  ;; A source-only package may depend on exports we cannot inspect. A
  ;; shadow declaration can also reserve a name for a separate provider.
  (let* ((package (source-owner package)) (contexts (gethash package *lint-index*)))
    (and (not (member owner '("COMMON-LISP" "KEYWORD") :test #'equal))
         (if contexts
             (and (not (rest contexts))
                  (not (context-uncertain (first contexts)))
                  (not (gethash name (context-imports (first contexts))))
                  (every (lambda (used) (or (gethash (source-owner used) *lint-index*) (source-package used)))
                         (context-uses (first contexts))))
             (source-package package))
         (or (gethash owner *lint-index*) (source-package owner))
         ;; A provider can re-export an inherited or imported name.
         (or (equal owner package) (equal (symbol-home owner name) owner)))))

(defun lint-name-visible-p (owner name)
  (and owner name (observed-value (list* :visible *lint-package* owner name))))

(defun exported-p (owner name)
  (unless (setf owner (source-owner owner)) (return-from exported-p nil))
  (or (loop for names in (gethash (cons :external owner) *lint-index*) thereis (gethash name names))
      (and (not (gethash owner *lint-index*))
           (let ((package (source-package owner)))
             (and package (eq (nth-value 1 (find-symbol name package)) :external))))))

(defun symbol-home (owner name &optional defining)
  ;; Follow re-exports, including imports through package nicknames.
  ;; Cyclic source declarations cannot establish a unique home.
  (let ((seen nil))
    (loop
      (unless (setf owner (source-owner owner)) (return nil))
      (let* ((entries (gethash owner *lint-index*)) (context (first entries))
             (home (and context (gethash name (context-imports context)))))
        (when (or (rest entries) (and context (context-uncertain context))) (return nil))
        (unless context
          (let ((package (source-package owner)))
            (multiple-value-bind (symbol status) (when package (find-symbol name package))
              (return (cond ((not status) owner)
                            ((and (eq status :inherited) (gethash (cons owner name) *lint-index*)) nil)
                            ((symbol-package symbol) (package-name (symbol-package symbol))))))))
        (unless home
          (dolist (used (context-uses context))
            (when (exported-p used name)
              (let ((target (source-owner used)))
                (when (and home (not (equal home target))) (return-from symbol-home nil))
                (setf home target))))
          ;; An open definition may shadow a name still inherited in the
          ;; image. Never apply a foreign signature in that case.
          (when (and home (not defining) (source-facts (cons owner name))) (return nil)))
        (when (or (not home) (equal home owner)) (return owner))
        (unless seen (setf seen (make-hash-table :test 'equal)))
        (when (gethash owner seen) (return nil))
        (setf (gethash owner seen) t owner home)))))

(defun standard-definition-name (package spelling)
  ;; A DEFUN does not intern a fresh symbol over an inherited one. Resolve
  ;; the name before considering the proposed definition. Without a source
  ;; package declaration an unqualified name might be read in any package.
  (let* ((entries (gethash package *lint-index*)) (context (first entries)))
    (unless (or (rest entries) (and context (context-uncertain context))
                (eql 0 (search "#:" spelling)))
      (multiple-value-bind (owner name prefix visibility valid)
          (resolve-name (or context (make-context :namespace package)) spelling)
        (declare (ignore prefix visibility))
        (when (and valid
                   (if owner (equal owner "COMMON-LISP")
                       (and context (equal "COMMON-LISP" (symbol-home package name t)))))
          (multiple-value-bind (symbol status) (find-symbol name (symbol-package 'cons))
            (when (and (eq status :external) (fboundp symbol)
                       (or owner
                           (let ((live (source-package package)))
                             (or (null live) (eq symbol (find-symbol name live))))))
              name)))))))

(defun resolve-token (package spelling)
  (when (or (eql 0 (search "#:" spelling)) (zerop (length spelling))) (return-from resolve-token nil))
  ;; In the common case the source contains an unqualified name. Keep
  ;; this fact so rechecking the live package needs no token processing.
  (unless (or (find #\: spelling) (find #\| spelling) (find #\\ spelling))
    (let* ((name (string-upcase spelling)) (owner (symbol-home package name)))
      (return-from resolve-token (values (when owner (cons owner name)) name))))
  (let ((context (or (first (gethash (source-owner package) *lint-index*)) (make-context :namespace package))))
    (multiple-value-bind (owner name prefix visibility valid) (resolve-name context spelling)
      (declare (ignore prefix))
      (when (and valid (plusp (length name))
                 (or (not (eq visibility :external)) (equal owner "KEYWORD") (exported-p owner name)))
        (let ((home (if (equal owner "KEYWORD") owner (symbol-home (or owner package) name))))
          (when home (cons home name)))))))

(defun live-variable-value (session doc node)
  (let* ((*lint-index* (ensure-index session))
         (context (context-at doc (node-start node)))
         (id (resolve-token (context-namespace context) (atom-text node)))
         (package (and id (source-package (car id))))
         (symbol (and package (find-symbol (cdr id) package))))
    (when (and symbol (eq (symbol-package symbol) package) (boundp symbol))
      (symbol-value symbol))))

(defun binding-signature (item)
  (let* ((doc (binding-document item)) (form (binding-form item))
         (*lint-package* (context-namespace (binding-context item))))
    (unless (or (document-problems doc)
                (and (document-barrier doc) (>= (node-start form) (document-barrier doc))))
      (let* ((spelling (atom-text (first (parts form))))
             (head (if (string-equal spelling "DEFUN")
                       (cons (symbol-home *lint-package* "DEFUN") "DEFUN")
                       (resolve-token *lint-package* spelling))))
        (when (equal (car head) "COMMON-LISP")
          (cond ((equal (cdr head) "DEFUN") (lint-parameters (third (parts form))))
                ((member (cdr head) '("DEFGENERIC" "DEFMETHOD") :test #'equal) :function)
                ((equal (cdr head) "DEFMACRO") :macro)))))))

(defun document-signatures (doc)
  ;; Closed guest files contribute detached facts only. Resolve them in
  ;; their own package environment, without recursively opening callees.
  (let ((*lint-index* (make-hash-table :test 'equal)) (out (make-hash-table :test 'equal)))
    (index-document *lint-index* doc)
    (loop for key being the hash-keys of *lint-index* using (hash-value values)
          when (and (consp key) (stringp (car key))) do
      (setf (gethash key out)
            (when (and (first values) (null (rest values)))
              (declared-signature (car key) (cdr key) (binding-signature (first values))))))
    out))

(defun global-signature (owner name)
  (let* ((definitions (source-facts (cons owner name)))
         (symbol (installed-operator owner name)))
    (when definitions
      (when (or (rest definitions) (not (first definitions))) (return-from global-signature nil))
      (when (current-binding-p (first definitions) name symbol)
        (return-from global-signature
          (declared-signature owner name (binding-signature (first definitions))))))
    (cond ((null symbol)
           ;; Absence must be distinct from an unknown signature. In
           ;; particular a generic function, a conflicting source or an
           ;; unrecognized declaration supplies no evidence of absence.
           (let ((factory (gethash (list* :factory owner name) *lint-index*)))
             (or (declared-signature owner name (and factory (structure-signature owner name)))
                 (and (or factory (generated-function-p owner name)) :function)
                 (unless (or definitions (gethash (list* :ftype owner name) *lint-index*))
                   :missing))))
          ((or (macro-function symbol) (special-operator-p symbol)) :macro)
          (t
           (let ((function (fdefinition symbol)))
             (if (typep function 'generic-function) :function
               (multiple-value-bind (signature found) (loaded-signature *lint-session* symbol function)
                 (if found signature
                     (or (cl-signature-arity (miricl-editor-docs:signature function)) :function)))))))))
