;;;; JavaScript completion observes live descriptors. A target lasts for one
;;;; request and retains a path, never the result of reading a property.
(in-package #:miriclj.nrepl)

(defun starts-with (text prefix)
  (and (<= (length prefix) (length text)) (string= prefix text :end2 (length prefix))))

(defun javascript-info (description owner name)
  (when description
    (let* ((kind (getf description :kind))
           (info (dict "ns" owner "name" name "js-kind" kind
                       "type" (if (equal kind "function") "function" "var")))
           (doc (getf description :documentation))
           (signature (getf description :signature))
           (source (getf description :source)))
      (when doc (setf (gethash "doc" info) doc))
      (when signature
        (setf (gethash "arglists" info) signature (gethash "arglists-str" info) signature))
      (when source (setf (gethash "file" info) source))
      info)))

(defun javascript-candidate (info text extras)
  (when info
    (setf (gethash "candidate" info) text)
    (remhash "name" info)
    (remhash "file" info)
    (remhash "arglists-str" info)
    (unless (or (member "docs" extras :test #'equal) (member "doc" extras :test #'equal))
      (remhash "doc" info))
    (unless (member "arglists" extras :test #'equal) (remhash "arglists" info))
    info))

(defun module-info (ns name)
  (multiple-value-bind (module key) (miriclj::module-binding name ns)
    (when (and module key (miriclj::javascript-available-p))
      ;; A saved alias can survive a Node session in which its module was
      ;; loaded on demand. A missing target has no help in this instance.
      (javascript-info (js:describe-path module key) module key))))

(defvar *js-target-installed* nil)
(unless *js-target-installed*
  (defstruct (js-target (:constructor js-target (root path owner &optional keys))) root path owner keys)
  (setf *js-target-installed* t))

(defun global-path (name)
  ;; A partial path is common while typing. Reject empty components before
  ;; calling the frontend parser, which diagnoses them in source programs.
  (when (and (miriclj::js-name-p name) (not (char= #\. (char name 3)))
             (not (miriclj::constructor-name-p name)) (not (search ".." name))
             (< (count #\. name) 64))
    (miriclj::js-path nil name)))

(defun js-child (target key)
  (when (and target (not (member key (js-target-keys target) :test #'equal)))
    (js-target (js-target-root target) (append (js-target-path target) (list key))
               (js-target-owner target))))

(defun js-symbol-target (name ns locals)
  (let ((local (assoc name locals :test #'equal)))
    (cond ((miriclj::js-name-p name)
           (let ((path (global-path name))) (when path (js-target nil path name))))
          (local (cdr local))
          (t (multiple-value-bind (module key) (miriclj::module-binding name ns)
               (if module
                   (js-target module (when key (list key)) module)
                   ;; Read the stored root directly. Never deref arbitrary
                   ;; values or invoke a Var, even when it is a constructor.
                   (let* ((var (miriclj::find-var (miriclj::resolve-qualified name ns)))
                          (root (and var (miriclj::clj-var-root var))))
                     (when (miriclj::foreign-value-p root) (js-target root nil name)))))))))

(defun js-hint (form)
  (let* ((meta (miriclj::form-meta form))
         (tag (and meta (miriclj::value-get meta (miriclj::keyword-value "tag"))))
         (name (and (miriclj::named-value-p tag) (miriclj::named-value-text tag)))
         (path (global-path name)))
    (when path (js-target nil (append path '("prototype")) name))))

(defun js-receiver (form ns locals)
  ;; Recognize only receivers for which syntax or an existing value supplies
  ;; a target. Constructor calls select the prototype without running them.
  (when form
    (let ((value (miriclj::form-value form)))
      (case (miriclj::form-kind form)
        (:symbol (or (js-hint form) (js-symbol-target value ns locals)))
        (:literal
         (let ((class (cond ((miriclj::clj-string-p value) "String")
                            ((realp value) "Number") ((member value '(t :false)) "Boolean"))))
           (when class (js-target nil (list class "prototype") (concatenate 'string "js/" class)))))
        (:js-array (js-target nil '("Array" "prototype") "js/Array"))
        (:js-object
         (let ((keys (loop for (key) on value by #'cddr collect (miriclj::form-value key))))
           (unless (member "__proto__" keys :test #'equal)
             (js-target nil '("Object" "prototype") "js/Object" keys))))
        (:list
         (let ((op (miriclj::operator-name form)))
           (cond ((equal op "new") (js-child (js-receiver (second value) ns locals) "prototype"))
                 ((miriclj::constructor-name-p op)
                  (js-child (js-symbol-target (subseq op 0 (1- (length op))) ns locals) "prototype"))
                 ((miriclj::dot-name-p op)
                  (multiple-value-bind (receiver key field) (miriclj::dot-parts form)
                    (when field (js-child (js-receiver receiver ns locals) key)))))))))))

(defun module-string-p (spec)
  (when (equal (miriclj::operator-name spec) "quote")
    (setf spec (second (miriclj::form-value spec))))
  (when (and spec (eq (miriclj::form-kind spec) :vector))
    (setf spec (first (miriclj::form-value spec))))
  (and spec (eq (miriclj::form-kind spec) :literal)
       (stringp (miriclj::form-value spec))
       (starts-with (miriclj::form-value spec) "__prefix__")))

(defun js-bind-local (pattern locals &optional target)
  ;; A binding with unknown value still hides a stored root or module
  ;; alias. Inspect patterns as syntax. Never run destructuring defaults.
  (flet ((short-name (item)
           (let ((text (miriclj::form-value item)))
             (subseq text (1+ (or (position #\/ text) -1))))))
    (case (miriclj::form-kind pattern)
      (:symbol (push (cons (short-name pattern) (or (js-hint pattern) target)) locals))
      (:vector
       (dolist (item (miriclj::form-value pattern))
         (setf locals (js-bind-local item locals))))
      (:map
       (loop for (key value) on (miriclj::form-value pattern) by #'cddr
             for directive = (and (eq (miriclj::form-kind key) :keyword) (short-name key))
             while value do
               (cond ((and (member directive '("keys" "strs" "syms") :test #'equal)
                           (eq (miriclj::form-kind value) :vector))
                      (dolist (item (miriclj::form-value value))
                        (when (member (miriclj::form-kind item) '(:symbol :keyword))
                          (push (cons (short-name item) (js-hint item)) locals))))
                     ((equal directive "as") (setf locals (js-bind-local value locals)))
                     ((not directive) (setf locals (js-bind-local key locals)))))))
    locals))

(defun js-context-target (ns context short)
  ;; CIDER sends the enclosing source with the symbol at point replaced by
  ;; __prefix__. Parse it as syntax, without invoking macros or data readers.
  (when (and (stringp context) (<= (length context) 16384)
             (or short (find #\. context) (search "set!" context) (search "require" context))
             (search "__prefix__" context))
    (let ((miriclj::*current-namespace* ns)
          (reader (miriclj:make-source-reader context "<completion>" :syntax)))
      (labels ((marker (node) (miriclj::token-is node :symbol "__prefix__"))
               (walk-arity (parts locals)
                 (when (and parts (eq (miriclj::form-kind (first parts)) :vector))
                   (let ((scope (js-bind-local (first parts) locals)))
                     (dolist (item (rest parts)) (walk item scope)))))
               (walk-function (parts locals)
                 (let ((signature (member :vector parts :key #'miriclj::form-kind)))
                   (if signature (walk-arity signature locals)
                       (dolist (arm parts)
                         (when (eq :list (miriclj::form-kind arm))
                           (walk-arity (miriclj::form-value arm) locals))))))
               (walk (node locals)
                 (when (member (miriclj::form-kind node) '(:list :map :vector :set :js-array :js-object))
                   (let* ((items (miriclj::form-value node))
                          (name (miriclj::operator-name node))
                          (op (if (and name (starts-with name "clojure.core/"))
                                  (subseq name (length "clojure.core/")) name))
                          (receiver (second items)) (member (third items)))
                     (cond ((and (equal op "require")
                                 (some #'module-string-p (rest items)))
                            (return-from js-context-target :available))
                           ((and (eq (miriclj::form-kind node) :list)
                                 (miriclj::token-is (first items) :keyword "require")
                                 (some #'module-string-p (rest items)))
                            (return-from js-context-target :registered))
                           ((and receiver
                                 (if short (equal op "__prefix__")
                                     (or (and (equal op ".")
                                              (or (marker member)
                                                  (and member (equal (miriclj::operator-name member) "__prefix__"))))
                                         (and (equal op "set!") (marker member)))))
                            (return-from js-context-target (js-receiver receiver ns locals)))
                           ((member op '("fn" "fn*" "defn" "defn-") :test #'equal)
                            (when (and receiver (eq :symbol (miriclj::form-kind receiver)))
                              (setf locals (js-bind-local receiver locals)))
                            (return-from walk (walk-function (rest items) locals)))
                           ((and (equal op "this-as") receiver)
                            (setf locals (js-bind-local receiver locals) items (cddr items)))
                           ((and (member op '("catch" "handle") :test #'equal) member)
                            (setf locals (js-bind-local member locals) items (cdddr items)))
                           ((and (equal op "letfn") receiver (eq :vector (miriclj::form-kind receiver)))
                            (let ((specs (miriclj::form-value receiver)))
                              (dolist (spec specs)
                                (when (miriclj::operator-name spec)
                                  (push (cons (miriclj::operator-name spec) nil) locals)))
                              (dolist (spec specs)
                                (when (miriclj::operator-name spec)
                                  (walk-function (rest (miriclj::form-value spec)) locals))))
                            (setf items (cddr items)))
                           ((and (member op '("let" "let*" "loop" "loop*" "when-let" "when-some"
                                              "if-let" "if-some" "binding" "with-redefs") :test #'equal)
                                 receiver (eq :vector (miriclj::form-kind receiver)))
                            ;; The else arm retains the outer scope.
                            (when (and (cdddr items) (member op '("if-let" "if-some") :test #'equal))
                              (dolist (item (cdddr items)) (walk item locals))
                              (setf items (subseq items 0 3)))
                            (loop for (binding init) on (miriclj::form-value receiver) by #'cddr
                                  while init do
                                    (walk init locals)
                                    ;; A loop can recur with a different value.
                                    (setf locals (js-bind-local binding locals
                                                   (unless (member op '("loop" "loop*" "binding" "with-redefs")
                                                                   :test #'equal)
                                                     (js-receiver init ns locals)))))
                            (setf items (cddr items))))
                     (dolist (item items) (walk item locals))))))
        (handler-case
            (let ((form (miriclj:read-form reader))) (when form (walk form nil)))
          (miriclj:clj-error () nil))))))

(defun javascript-selection (name ns context)
  ;; Return target, spelling before the member, fragment and method-only flag.
  (when (and (<= (length name) 4096) (miriclj::javascript-available-p))
    (if (starts-with name "js/")
        (let* ((dot (position #\. name :from-end t))
               (path (when dot (global-path (subseq name 0 dot))))
               (start (if dot (1+ dot) 3)))
          (when (or path (not dot))
            (values (js-target nil path "js") (subseq name 0 start) (subseq name start) nil)))
        (let* ((short (miriclj::dot-name-p name))
               (target (js-context-target ns context short)))
          (when target
            (let* ((field (starts-with name (if short ".-" "-")))
                   (start (+ (if short 1 0) (if field 1 0))))
              (values target (subseq name 0 start) (subseq name start) (not field))))))))

(defun js-member-info (target head key method)
  (let ((description
          (if (member key (js-target-keys target) :test #'equal)
              '(:kind "unknown")
              (apply #'js:describe-path (js-target-root target)
                     (append (js-target-path target) (list key))))))
    (when (or (not method) (equal (getf description :kind) "function"))
      (javascript-info description (js-target-owner target)
                       (if (starts-with head "js/") (concatenate 'string (subseq head 3) key) key)))))

(defun interop-info (name ns context)
  (multiple-value-bind (target head key method) (javascript-selection name ns context)
    (when (js-target-p target) (values (js-member-info target head key method) t))))

(defun interop-candidates (prefix ns context extras)
  (multiple-value-bind (target head fragment method) (javascript-selection prefix ns context)
    (when (member target '(:available :registered))
      (return-from interop-candidates
        (values (loop for name in (if (eq target :available) (js:available-modules) (js:modules))
                      when (starts-with name prefix) collect (dict "candidate" name "type" "namespace"))
                t)))
    (when target
      (let ((members (apply #'js:members (js-target-root target) (js-target-path target)))
            (results nil))
        (dolist (key (union members (js-target-keys target) :test #'equal))
          (when (and (stringp key) (starts-with key fragment) (miriclj::valid-name-p key)
                     (not (find #\/ key)) (not (some #'miriclj::delimiter-p key))
                     (not (and (starts-with head "js/") (find #\. key))))
            (let* ((info (js-member-info target head key method))
                   (candidate (javascript-candidate info (concatenate 'string head key) extras)))
              (when candidate (push candidate results)))))
        (values results t)))))
