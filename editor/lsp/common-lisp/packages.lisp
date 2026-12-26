;;;; DEFPACKAGE works on unevaluated string designators. Compare the
;;;; names themselves, including case, independently of symbol identity.
(in-package #:miricl-lsp)

(defparameter *package-options*
  '(:nicknames :documentation :use :shadow :shadowing-import-from
    :import-from :export :intern :size :local-nicknames))

(defun package-literal (doc context site)
  (when site
    (case (node-kind site)
      ((:atom :string)
       (unless (decimal-constant (atom-text site)) (package-designator site context)))
      (:list (unless (parts site) "NIL"))
      (:opaque
       ;; Only a single literal character. Leave named characters, reader
       ;; computation, long tokens and other dispatch macros alone.
       (let ((start (node-start site)) (text (document-text doc)))
         (when (and (= (- (node-end site) start) 3)
                    (char= (char text start) #\#) (char= (char text (1+ start)) #\\))
           (string (char text (+ start 2)))))))))

(defun lint-package-name (doc context site)
  (if (and (not (eq (node-kind site) :string)) (non-symbol-site-p site))
      (progn
        (lint-finding site "invalid-package-name"
          "A package or symbol name must be a string, symbol or character.")
        nil)
      (package-literal doc context site)))

(defun package-name-conflict (key groups)
  ;; SHADOW, INTERN and both imports are pairwise disjoint. EXPORT
  ;; participates only in the additional restriction on INTERN.
  (loop for group in groups
        when (and (not (eq key group))
                  (or (eq key :intern) (eq group :intern)
                      (and (not (eq key :export)) (not (eq group :export)))))
          return group))

(defun lint-package-alias (doc context site aliases)
  (let ((pair (lint-list-items site)))
    (cond
      ((and (second pair) (null (cddr pair)))
       (let* ((name (lint-package-name doc context (first pair)))
              (target (lint-package-name doc context (second pair)))
              (previous (gethash name aliases)))
         ;; A nickname and a full name can denote the same package.
         ;; An unknown package might become such an alias when loaded.
         (when (and name target)
           (if previous
               (unless (equal previous target)
                 (let ((a (observed-value (cons :package-target previous)))
                       (b (observed-value (cons :package-target target))))
                   (when (and b (not a)) (setf (gethash name aliases) target))
                   (when (and a b (not (equal a b)))
                     (lint-finding (first pair) "conflicting-local-nickname"
                       "This local nickname already denotes a different package."))))
               (setf (gethash name aliases) target)))))
      ((or pair (and (eq (node-kind site) :list) (null (parts site)))
           (member (node-kind site) '(:atom :string :vector :function)))
       (lint-finding site "invalid-local-nickname"
         "Each local nickname requires a pair (nickname package-name).")))))

(defun lint-package-definition (doc args head)
  (let ((context (context-at doc (node-start head))) (singletons nil)
        (groups (make-hash-table :test 'equal)) (aliases (make-hash-table :test 'equal)))
    (unless args
      (lint-finding head "invalid-package-name" "DEFPACKAGE requires a package name.")
      (return-from lint-package-definition))
    (lint-package-name doc context (first args))
    (loop for clause in (rest args)
          for parts = (lint-list-items clause) for option = (first parts)
          for key = (class-option-key option) for items = (rest parts) do
      (checkpoint)
      (cond
        ((or (member (node-kind clause) '(:atom :string :function :vector))
             (and (eq (node-kind clause) :list) (null (parts clause)))
             (and option (non-symbol-site-p option)))
         (lint-finding (or option clause) "invalid-package-option"
           "Expected a package option such as (:USE :CL)."))
        ((member key '(:size :documentation))
         (let* ((site (first items)) (text (atom-text site)) (size (decimal-constant text)))
           (cond ((member key singletons)
                  (lint-finding option "duplicate-package-option"
                    "This option can appear only once in DEFPACKAGE."))
                 ((or (not site) (rest items))
                  (lint-finding option "invalid-package-option" "This option requires exactly one argument."))
                 ((eq key :documentation)
                  (when (invalid-docstring-p site)
                    (lint-finding site "invalid-package-option" "Package documentation must be a string.")))
                 ((or (and size (minusp size)) (and text (notany #'digit-char-p text))
                      (member (node-kind site) '(:string :list :vector :function)))
                  (lint-finding site "invalid-package-option" "Package size must be a nonnegative integer."))))
         (pushnew key singletons))
        ((member key *package-options*)
         (when (member key '(:import-from :shadowing-import-from))
           (if items (lint-package-name doc context (pop items))
               (lint-finding option "invalid-package-option" "An import option requires a source package.")))
         (dolist (site items)
           (if (eq key :local-nicknames)
               (lint-package-alias doc context site aliases)
               (let ((name (lint-package-name doc context site)))
                 (when (and name (not (member key '(:use :nicknames))))
                   (let ((conflict (package-name-conflict key (gethash name groups))))
                     (if conflict
                         (lint-finding site "conflicting-package-symbol"
                           (format nil "The same name cannot appear in :~A and :~A."
                                   (symbol-name conflict) (symbol-name key)))
                         (pushnew key (gethash name groups)))))))))))))

(defun package-completion-target (session doc point path site steps)
  ;; Check the enclosing operation before interpreting a keyword list as
  ;; an option, especially in the presence of a user-defined DEFPACKAGE.
  (let* ((form (first steps)) (outer (second steps)) (parent (third steps))
         (op (operator-name form)) (args (cdr (parts form))))
    (flet ((standard (node name)
             (and (equal (operator-name node) name)
                  (standard-call-p session doc path node (string-upcase name))))
           (index ()
             (loop for child in (parts form)
                   while (and (not (eq site child)) (<= (node-end child) point)) count t)))
      (cond
        ((and (standard outer "defpackage") (not (eq form (second (parts outer)))))
         (let ((position (index)))
           (cond ((zerop position) (values :option outer))
                 ((equal op ":use") (values :package outer))
                 ((member op '(":import-from" ":shadowing-import-from") :test #'equal)
                  (if (= position 1) (values :package outer)
                      (values :symbol outer (first args))))
                 ((equal op ":export") (values :symbol outer (second (parts outer))))
                 ((equal op ":shadow") (values :shadow outer)))))
        ((and (equal (operator-name outer) ":local-nicknames")
              (standard parent "defpackage") (= (index) 1))
         (values :package parent))
        ((and (standard form "defpackage") (> (index) 1)) (values :clause form))
        ((and (standard form "in-package") (= (index) 1)) :package)
        ;; Function arguments can be ordinary expressions. Intercept
        ;; only strings and keywords in a known designator position.
        ((and site (or (eq (node-kind site) :string) (eql 0 (position #\: (atom-text site)))))
         (cond ((and (standard form "find-package") (= (index) 1)) :package)
               ((and (member op '("find-symbol" "intern" "export" "unexport" "import"
                                  "shadow" "shadowing-import" "unintern") :test #'equal)
                     (= (index) 2) (standard form op)) :package)
               ((and (standard form "find-symbol") (= (index) 1) (eq (node-kind site) :string)
                     (or (null (second args)) (eq (node-kind (second args)) :string)
                         (eql 0 (position #\: (atom-text (second args))))))
                (values :symbol nil (second args)))))))))

(defun map-source-package-names (session offer)
  (loop for doc being the hash-values of (session-documents session) do
    (checkpoint)
    (dolist (item (document-definitions doc))
      (when (eq :namespace (binding-kind item))
        (funcall offer (binding-name item) (binding-owner item))
        (loop for clause in (cddr (parts (binding-form item)))
              when (equal (operator-name clause) ":nicknames") do
          (loop for name in (rest (parts clause)) do
            (funcall offer (package-literal doc (binding-context item) name) (binding-owner item))))))))

(defun map-package-names (session context global offer)
  (unless global (dolist (entry (context-aliases context)) (funcall offer (car entry))))
  (map-source-package-names session (lambda (name owner) (declare (ignore owner)) (funcall offer name)))
  (dolist (package (list-all-packages))
    (funcall offer (package-name package))
    (mapc offer (package-nicknames package))))

(defun package-symbol-group (clause)
  (let* ((op (operator-name clause)) (items (cdr (parts clause))))
    (cond ((equal op ":import-from") (values :import-from (rest items)))
          ((equal op ":shadowing-import-from") (values :shadowing-import-from (rest items)))
          ((equal op ":shadow") (values :shadow items))
          ((equal op ":export") (values :export items))
          ((equal op ":intern") (values :intern items)))))

(defun exclude-package-names (doc context declaration form site seen)
  ;; Exclude already listed names and names that would introduce a
  ;; disjointness violation. Re-exports of imported names remain valid.
  (let ((key (package-symbol-group form)))
    (loop for clause in (cddr (parts declaration)) do
      (multiple-value-bind (group names) (package-symbol-group clause)
        (when (and group (or (eq key group) (package-name-conflict key (list group))))
          (dolist (item names)

            (unless (eq item site)
              (setf (gethash (package-literal doc context item) seen) t))))))))

(defun map-package-symbols (session doc owner external offer)
  ;; Imports may name internal symbols and symbols with no function or
  ;; value binding. A package being shadowed contributes only exports.
  (unless (or (gethash owner (ensure-index session)) (source-package owner))
    (block nickname
      (map-source-package-names session
        (lambda (name target)
          (when (equal name owner) (setf owner target) (return-from nickname))))))
  (dolist (names (gethash (cons :external owner) (ensure-index session)))
    (loop for name being the hash-keys of names do (funcall offer name)))
  (unless external
    (map-definitions session doc
      (lambda (item)
        (when (equal (binding-owner item) owner)
          (let ((context (binding-context item)))
            (if (eq (binding-kind item) :namespace)
                (loop for clause in (cddr (parts (binding-form item))) do
                  (multiple-value-bind (key names) (package-symbol-group clause)
                    (unless (eq key :export)
                      (dolist (site names)
                        (funcall offer (package-literal (binding-document item) context site))))))
                (unless (setter-spelling-p (binding-name item))
                  (funcall offer (canonical-name context item)))))))))
  (let ((package (source-package owner)))
    (when package
      (if external
          (do-external-symbols (symbol package) (funcall offer (symbol-name symbol)))
          (do-symbols (symbol package) (funcall offer (symbol-name symbol)))))))

(defun package-fragment (context spelling stringp)
  (if stringp
      (with-output-to-string (out)
        (loop for i from 0 below (length spelling) do
          (when (and (char= (char spelling i) #\\) (= (incf i) (length spelling))) (return))
          (write-char (char spelling i) out)))
      ;; Leave qualified symbol references to ordinary completion, but
      ;; allow literal colons inside escaped names like #:|app:read|.
      (let ((start (cond ((eql 0 (search "#:" spelling)) 2)
                         ((eql 0 (position #\: spelling)) 1) (t 0))))
        (multiple-value-bind (owner name) (resolve-name context (subseq spelling start))
          (unless owner name)))))

(defun package-completions (session doc point path)
  (let* ((node (first path)) (site (and node (member (node-kind node) '(:string :atom)) node))
         (steps (if site (cdr path) path)) (form (first steps))
         (stringp (and site (eq (node-kind site) :string)))
         (start (if site (+ (node-start site) (if stringp 1 0)) point))
         (end (if site (- (node-end site) (if (and stringp (not (node-incomplete site))) 1 0)) point)))
    (unless (and form (eq (node-kind form) :list) (> point (node-start form))
                 (<= start point end) (<= (- end start) 1024))
      (return-from package-completions))
    (multiple-value-bind (kind declaration source)
        (package-completion-target session doc point path site steps)
      (unless kind (return-from package-completions))
      (let* ((text (document-text doc)) (spelling (subseq text start point))
             (context (query-context session doc point))
             (keyword (member kind '(:option :clause)))
             (prefix (cond (stringp "") (keyword ":") ((not site) "#:")
                           ((eql 0 (search "#:" spelling)) "#:")
                           ((eql 0 (position #\: spelling)) ":") (t "")))
             (part (package-fragment context spelling stringp))
             (items (js:array)) (seen (make-hash-table :test 'equal)) (count 0)
             (more nil) (budget 16384) (range (span session doc start end)))
        (when (or (not part) (and keyword stringp)
                  (position #\Newline text :start start :end end)
                  (position #\Return text :start start :end end))
          (return-from package-completions))
        (when (and declaration (member kind '(:symbol :shadow)))
          (exclude-package-names doc context declaration form site seen))
        (when (and declaration (equal (operator-name form) ":use"))
          (setf (gethash "KEYWORD" seen) t))
        (labels ((insert (label)
                   (cond (stringp
                          (with-output-to-string (out)
                            (loop for c across label do
                              (when (find c "\\\"") (write-char #\\ out))
                              (write-char c out))
                            (when (node-incomplete site) (write-char #\" out))))
                         ((eq kind :clause) (concatenate 'string "(" label " )"))
                         (t label)))
                 (offer (name)
                   (when (zerop (logand (decf budget) 127)) (checkpoint))
                   (when (or (minusp budget) (>= count 256))
                     (setf more t)
                     (throw 'enough nil))
                   (when (and name (<= (length part) (length name) 1024)
                              (string-equal part name :end2 (length part)) (not (gethash name seen))
                              (not (find-if (lambda (c) (< (char-code c) 32)) name)))
                     (incf count)
                     (setf (gethash name seen) t)
                     (let ((label (if stringp name (concatenate 'string prefix (display-name name spelling)))))
                       (js:invoke items "push"
                         (js:object "label" label "kind" (cond (keyword 14) ((eq kind :package) 9) (t 6))
                                    "textEdit" (js:object "range" range "newText" (insert label))))))))
          (catch 'enough
            (case kind
              ((:option :clause)
               (dolist (option *package-options*)
                 (unless (and (member option '(:size :documentation))
                              (loop for clause in (cddr (parts declaration))
                                    thereis (and (not (eq form clause))
                                                 (equal (operator-name clause)
                                                        (if (eq option :size) ":size" ":documentation")))))
                   (offer (symbol-name option)))))
              (:package (map-package-names session context (equal (operator-name (second steps))
                                                                ":local-nicknames") #'offer))
              (:symbol
               (let ((name (if source (package-literal doc context source) (context-namespace context))))
                 (when name (map-package-symbols session doc (qualified-owner context name) nil #'offer))))
              (:shadow
               (let ((owner (package-literal doc context (second (parts declaration)))))
                 (when owner
                   (dolist (package (gethash (canonical-package owner) (ensure-index session)))
                     (dolist (used (context-uses package))
                       (map-package-symbols session doc used t #'offer))))))))
          (js:object "isIncomplete" more "items" items))))))
