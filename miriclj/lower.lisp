;;;; Lower positioned Clojure forms directly into the guest compiler's object HIR.
(in-package :miriclj)

(defstruct unbound-root qualified-name)
(defstruct clj-var qualified-name namespace root-cell macro-p dynamic-p inline-arities
  (state (make-reference-state)))
;; CAR holds the live root even after unmap. CDR points back to the
;; owner until the first thread binding. Keep the cycle out of printing.
(defmethod print-object ((var clj-var) stream)
  (print-unreadable-object (var stream :type t)
    (write (clj-var-qualified-name var) :stream stream))
  var)

(defun clj-var-root (var) (car (clj-var-root-cell var)))
(defun (setf clj-var-root) (value var) (setf (car (clj-var-root-cell var)) value))
(defvar *var-bindings* nil)
(defvar *pushed-bindings* nil)
(defvar *conveyed-bindings* nil)
(defstruct (clj-namespace (:constructor new-namespace (name))) name (state (make-reference-state))
  load-state source)
(defvar *loading-namespaces* nil)
;; Strings index the portable symbol keys. Only the symbol entry holds the Var.
;; Both entries follow the owning registry when a suite or thread binds *VARS*.
(defvar *vars* (make-hash-table :test 'equal))
(defvar *primary-vars* *vars*)
(defvar *namespaces* (make-hash-table :test 'equal))
(defvar *namespace-aliases* (make-hash-table :test 'equal))
(defvar *namespace-refers* (make-hash-table :test 'equal))
(defvar *module-specifiers* (make-hash-table :test 'equal))
(defvar *current-namespace* "user")
(defvar *expand-hook* nil)
(defvar *xref-hook* nil)
(defvar *pending-names* nil)
(defvar *predeclared-vars* nil)
(defvar *pending-protocols* nil)
(defvar *pending-class-names* nil)
(defvar *expansion-depth* 0)
(defvar *macro-expansions-left* 4096)
(defvar *recurrence* nil)
(defvar *recurrence-site* nil)
(defvar *bind-loop-call* nil)
(defvar *bind-captured-call* nil)
(defvar *bind-recursive-call* nil)
(defvar *javascript-this* nil)
(defvar *async-function* nil)
(defvar *definition-name* nil)
(defvar *evaluation-mode* nil)
(defvar *evaluation-depth* 0)
(defvar *debug-region* nil)
(defvar *debug-requested* nil)
(defvar *debug-expression-hook* nil)
(defvar *native-disassembly* :namespace)
(defvar *building-core-library* nil)
(defvar *library-direct-links* nil)
(defvar *default-direct-linking* :core)
(defvar *direct-linking* nil)

(defmacro with-evaluation-depth (&body body)
  `(let ((*evaluation-depth* (1+ *evaluation-depth*)))
     (when (> *evaluation-depth* 32)
       (raise-clj :compile "Nested eval or macro expansion limit exceeded"))
     ,@body))

#+sbcl (defvar *var-intern-lock* (sb-thread:make-mutex))

(defmacro with-registry-lock (&body body)
  #+sbcl `(sb-sys:without-interrupts (sb-thread:with-mutex (*var-intern-lock*) ,@body))
  #-sbcl `(miricl-threads:without-interrupts ,@body))

(defun intern-namespace (name)
  (or (gethash name *namespaces*)
      (let ((new (new-namespace (%name :symbol name))))
        (with-registry-lock
          (or (gethash name *namespaces*) (setf (gethash name *namespaces*) new))))))

(defun installed-namespace (name)
  (let ((owner (intern-namespace name)))
    (unless (clj-namespace-load-state owner)
      (with-registry-lock
        (unless (clj-namespace-load-state owner) (setf (clj-namespace-load-state owner) :loaded))))
    owner))

(defun clj-namespace-meta (ns) (reference-state-meta (clj-namespace-state ns)))

(defun qualified-name (namespace name) (concatenate 'string namespace "/" name))

(defun existing-symbol-key (name) (find-symbol name :miriclj.user))

(defun symbol-key (name)
  #+sbcl (intern name :miriclj.user)
  #-sbcl (or (existing-symbol-key name)
             (miricl-threads:without-interrupts (intern name :miriclj.user))))

(defun find-var (qualified)
  (let ((key (gethash qualified *vars*)))
    (when key (gethash key *vars*))))

(defun predeclare-var (qualified)
  (pushnew qualified *pending-names* :test #'equal)
  (pushnew qualified *predeclared-vars* :test #'equal))

(defun new-var (qualified &optional dynamic-p)
  (let* ((cell (cons (make-unbound-root :qualified-name qualified) nil))
         (new (make-clj-var :qualified-name qualified :root-cell cell :dynamic-p dynamic-p)))
    (setf (cdr cell) new)
    new))

(defun prepare-var (qualified)
  (or (find-var qualified) (new-var qualified)))

(defun publish-var (new)
  (let* ((qualified (clj-var-qualified-name new))
         (name (subseq qualified 0 (position #\/ qualified)))
         (owner (installed-namespace name)))
    ;; A competing intern may have published while we prepared the Var.
    ;; Defer interrupts across the recheck and both registry writes.
    (with-registry-lock
      (unless (eq owner (gethash name *namespaces*))
        (raise-clj :state "Namespace ~A was removed while defining ~A" name qualified))
      (let ((key (or (gethash qualified *vars*) (symbol-key qualified))))
        (or (gethash key *vars*)
            (setf (clj-var-namespace new) owner
                  (gethash qualified *vars*) key
                  (gethash key *vars*) new))))))

(defun intern-var (qualified)
  (or (find-var qualified) (publish-var (prepare-var qualified))))

(defun declare-required-var (var)
  ;; A bundled closure may already refer to this object. A different
  ;; live Var must never silently receive only half of its references.
  (unless (eq var (publish-var var))
    (raise-clj :state "Conflicting Var while loading ~A" (clj-var-qualified-name var))))

(defun install-qualified-var (qualified value &optional macro-p)
  (bind-var-root (intern-var qualified) value macro-p))

(defun install-var (namespace name value)
  (install-qualified-var (qualified-name namespace name) value))

(defun register-core-link (key function)
  ;; Qualified keys are interned in MIRICLJ.USER. Both the portable and
  ;; native library initializers fill the same slots used by compiled calls.
  (unless (boundp key)
    (set key (if (clj-function-p function)
                 (let ((entries (make-array (+ 2 (clj-function-limit function)) :initial-element nil)))
                   (setf (svref entries 0) function)
                   (dolist (entry (clj-function-fixed function))
                     (setf (svref entries (1+ (car entry))) (cdr entry)))
                   entries)
                 function))))

(defun install-core-function (qualified meta function)
  (let ((var (define-var qualified meta function)))
    (register-core-link (symbol-key qualified) function)
    var))

(defun parameter-vectors (arglists)
  (make-data :list (loop for args in arglists
                         collect (make-data :vector
                                   (loop for arg in args
                                         collect (%name :symbol (string-downcase arg)))))))

(defun install-extension (qualified arglists doc function &key redef)
  ;; Give host-defined extensions the same Var metadata as a written defn.
  (let ((meta (assoc-pair (assoc-pair nil (keyword-value "doc") doc)
                          (keyword-value "arglists") (parameter-vectors arglists))))
    (when redef (setf meta (assoc-pair meta (keyword-value "redef") t)))
    (if (equal (subseq qualified 0 (position #\/ qualified)) "clojure.core")
        (install-core-function qualified meta function)
        (define-var qualified meta function))))

(defun install-library-function (qualified meta function link)
  (let ((var (define-var qualified meta function)))
    ;; The definition initializer and its callers share LINK in the FASL.
    ;; Existing callers retain this generation if a later definition replaces it.
    (when (or (functionp function) (clj-function-p function))
      (register-core-link link function)
      (when *library-direct-links* (setf (gethash var *library-direct-links*) link)))
    var))

;; JVM Clojure 1.12.8 :inline and :inline-arities for the primitives
;; installed here. Fixed inliners without an arity filter reject bad calls.
(defun core-inline-arities (name)
  (cond ((member name '("+" "+'" "*" "*'" "/" "min" "max" "bit-and" "bit-or"
                        "bit-xor" "bit-and-not") :test #'equal) :two-or-more)
        ((member name '("-" "-'") :test #'equal) :one-or-more)
        ((member name '("<" "<=" "=" "==" ">=" ">" "identical?" "aget") :test #'equal) '(2))
        ((member name '("NaN?" "infinite?" "abs" "reduced?" "object-array") :test #'equal) '(1))
        ((member name '("get" "nth") :test #'equal) '(2 3))
        ((equal name "aset") '(3))
        ((member name '("boolean-array" "byte-array" "char-array" "double-array"
                        "float-array" "int-array" "long-array" "short-array") :test #'equal) '(1 2))
        ((member name '("bit-shift-left" "bit-shift-right" "unsigned-bit-shift-right"
                        "compare" "quot" "rem") :test #'equal) 2)
        ((member name '("aclone" "alength" "bit-not" "boolean" "byte" "bytes" "char"
                        "count" "dec" "dec'" "double" "float" "inc" "inc'" "int" "long"
                        "neg?" "nil?" "num" "pos?" "short" "zero?") :test #'equal) 1)))

(defun core-var (name)
  (let ((qualified (qualified-name "clojure.core" name)))
    (or (find-var qualified)
        (let ((function (core-function name)))
          (when function
            (register-core-link (symbol-key qualified) function)
            (let ((var (install-qualified-var qualified function)))
              (setf (clj-var-inline-arities var) (core-inline-arities name))
              var))))))

(defun resolve-qualified (name &optional (namespace *current-namespace*))
  (let ((slash (and (> (length name) 1) (position #\/ name))))
    (if slash
        (let ((prefix (subseq name 0 slash)) (tail (subseq name (1+ slash))))
          (let ((owner (or (gethash (qualified-name namespace prefix) *namespace-aliases*) prefix)))
            (when (string= owner "clojure.core") (core-var tail))
            (qualified-name owner tail)))
        (let ((local (qualified-name namespace name)))
          (cond ((or (find-var local) (member local *pending-names* :test #'equal)) local)
                ((eq (gethash local *namespace-refers*) :unmapped) local)
                ((gethash local *namespace-refers*))
                ;; A bare module alias denotes its live namespace object.
                ((and (plusp (hash-table-count *module-specifiers*))
                      (let ((owner (gethash local *namespace-aliases*)))
                        (and (gethash owner *module-specifiers*) (qualified-name owner "")))))
                ((core-var name) (qualified-name "clojure.core" name))
                (t local))))))

(defun resolved-builtin-type (name)
  ;; A Var in the current namespace takes precedence, including in
  ;; syntax-quoted forms expanded before its definition is installed.
  (let ((entry (builtin-type-entry name)))
    (when entry
      (let ((qualified (resolve-qualified name)))
        (unless (or (find-var qualified) (member qualified *pending-names* :test #'equal))
          entry)))))

(defun module-owner (specifier)
  ;; Alias resolution and syntax quote both produce qualified symbols.
  ;; Give each module a distinct internal owner with no embedded slash.
  ;; # cannot start an ordinary namespace token in the Clojure reader.
  (with-output-to-string (stream)
    (write-string "#js$" stream)
    (loop for ch across specifier do
      (if (or (alphanumericp ch) (find ch "._-")) (write-char ch stream)
          (format stream "$~X$" (char-code ch))))))

(defun module-binding (name &optional (namespace *current-namespace*))
  (when (plusp (hash-table-count *module-specifiers*))
    (let* ((qualified (resolve-qualified name namespace))
           (slash (position #\/ qualified))
           (module (gethash (subseq qualified 0 slash) *module-specifiers*)))
      (when module
        (values module (when (< (1+ slash) (length qualified))
                         (subseq qualified (1+ slash))))))))

(defun var-at (qualified)
  (or (find-var qualified) (raise-clj :resolution "Unbound Var ~A" qualified)))

(defmacro lookup-var-key (key)
  (let ((name (gensym)))
    `(let ((,name ,key))
       (or (gethash ,name *vars*) (raise-clj :resolution "Unbound Var ~A" (symbol-name ,name))))))

(defun var-at-key (key) (lookup-var-key key))

(defun require-var (value)
  (unless (clj-var-p value) (raise-clj :type "Expected a Var"))
  value)

(defmacro current-var-value (form)
  (let ((var (gensym)) (cell (gensym)))
    `(let* ((,var ,form)
            (,cell (clj-var-root-cell ,var))
            (bindings (and (or (not (cdr ,cell)) (not (eq *vars* *primary-vars*)))
                           *var-bindings*))
            ;; Check the most recent binding before searching the rest.
            (binding (when bindings
                       (let ((first (car bindings)))
                         (if (eq ,var (car first)) first
                             (let ((rest (cdr bindings)))
                               (when rest (assoc ,var rest :test #'eq))))))))
       (if binding (cdr binding) (car ,cell)))))

(defun var-value (var) (current-var-value var))

(defun read-var (qualified) (var-value (var-at qualified)))

(defun read-var-key (key) (current-var-value (lookup-var-key key)))

(defun pending-var-location (key)
  ;; A forward reference can be absent, even forever in an untaken branch.
  ;; Neither intern nor signal until the actual read.
  (when (eq *vars* *primary-vars*)
    (let ((var (gethash key *vars*)))
      (when var (clj-var-root-cell var)))))

;; The ordinary compiled path retains the Var, never a copy of its root.
;; A separately bound registry (e.g. an isolated test suite) owns its
;; mappings. Resolve there without changing the original link.
(defun linked-var (var)
  (if (eq *vars* *primary-vars*) var (var-at (clj-var-qualified-name var))))

(defun linked-root (var)
  (values (if (eq *vars* *primary-vars*)
              (car (clj-var-root-cell var))
              (var-value (var-at (clj-var-qualified-name var))))))

(defun mark-var-bound (var)
  ;; Monotone even after unwind. A conveyed binding can outlive its creator.
  (setf (cdr (clj-var-root-cell var)) nil)
  var)

(defun current-math-context ()
  ;; The reader also accepts decimals while the core library is bootstrapping.
  (let ((var (gethash 'miriclj.user::|clojure.core/*math-context*| *vars*)))
    (when var (var-value var))))

(defun require-symbol-text (symbol)
  (unless (and (named-value-p symbol) (eq :symbol (named-value-kind symbol)))
    (raise-clj :type "Expected a symbol"))
  (named-value-text symbol))

(defun namespace-object (designator)
  (if (clj-namespace-p designator) designator
      (let ((name (require-symbol-text designator)))
        (or (gethash name *namespaces*) (raise-clj :resolution "No such namespace ~A" name)))))

(defun namespace-binding-name (value)
  (unless (clj-namespace-p value) (raise-clj :type "Expected a namespace for *ns*"))
  (let ((name (named-value-text (clj-namespace-name value))))
    ;; Aliases and referrals are indexed by name. An old namespace
    ;; object must never modify the new owner's entries.
    (unless (eq value (gethash name *namespaces*))
      (raise-clj :state "Namespace ~A was removed" name))
    name))

(defcore "find-ns" (1 1) (name) (gethash (require-symbol-text name) *namespaces*))
(defcore "create-ns" (1 1) (name) (intern-namespace (require-symbol-text name)))
(defcore-forward "the-ns" (1 1) namespace-object)
(defcore "ns-name" (1 1) (ns) (clj-namespace-name (namespace-object ns)))
(defcore "all-ns" (0 0) ()
  (make-data :list (loop for ns being the hash-values of *namespaces* collect ns)))

(defun map-namespace-vars (owner public-only fn)
  (let ((size (length owner)) (private (keyword-value "private")))
    (loop for var being the hash-values of *vars* when (clj-var-p var) do
      (let ((name (clj-var-qualified-name var)))
        (when (and (eql size (position #\/ name)) (string= name owner :end1 size)
                   (not (and public-only
                             (truthy-p (value-get (reference-state-meta (clj-var-state var)) private)))))
          (funcall fn (subseq name (1+ size)) var))))))

(defun namespace-vars (ns public-only)
  (let ((vars (%collection :map #())))
    (map-namespace-vars (namespace-binding-name (namespace-object ns)) public-only
      (lambda (name var) (setf vars (assoc-pair vars (%name :symbol name) var))))
    vars))

(defcore "ns-interns" (1 1) (ns) (namespace-vars ns nil))
(defcore "ns-publics" (1 1) (ns) (namespace-vars ns t))
(defcore "loaded-libs" (0 0) ()
  (make-data :set (loop for owner being the hash-values of *namespaces*
                        when (eq (clj-namespace-load-state owner) :loaded)
                          collect (clj-namespace-name owner))))

(defun namespace-mappings (ns table)
  (let* ((name (namespace-binding-name (namespace-object ns)))
         (prefix (concatenate 'string name "/")) (size (length prefix))
         (map (%collection :map #())))
    (flet ((add (key value)
             (when value (setf map (assoc-pair map (%name :symbol key) value)))))
      (when (and (eq table *namespace-refers*) (not (equal name "clojure.core")))
        (map-namespace-vars "clojure.core" t
          (lambda (key var)
            (let ((local (qualified-name name key)))
              (unless (or (find-var local) (gethash local table))
                (add key var))))))
      (loop for key being the hash-keys of table using (hash-value target)
            when (and (stringp target) (> (length key) size) (string= prefix key :end2 size)) do
              (if (eq table *namespace-aliases*)
                  (add (subseq key size) (gethash target *namespaces*))
                  (unless (find-var key) (add (subseq key size) (find-var target))))))
    map))

(defcore "ns-aliases" (1 1) (ns) (namespace-mappings ns *namespace-aliases*))
(defcore "ns-refers" (1 1) (ns) (namespace-mappings ns *namespace-refers*))
(defcore "ns-map" (1 1) (ns)
  (conj-one (namespace-mappings ns *namespace-refers*) (namespace-vars ns nil)))
(defun local-symbol-name (symbol)
  (let ((name (require-symbol-text symbol)))
    (when (or (zerop (length name)) (namespace-separator name))
      (raise-clj :argument "Expected an unqualified symbol, got ~A" name))
    name))

(defcore "alias" (2 2) (alias ns)
  (let* ((key (qualified-name *current-namespace* (local-symbol-name alias)))
         (name (namespace-binding-name (namespace-object ns))) (old (gethash key *namespace-aliases*)))
    (when (and old (not (equal name old))) (raise-clj :state "Alias ~A already denotes ~A" key old))
    (setf (gethash key *namespace-aliases*) name))
  nil)

(defcore "ns-unalias" (2 2) (ns alias)
  (remhash (qualified-name (namespace-binding-name (namespace-object ns)) (local-symbol-name alias))
           *namespace-aliases*)
  nil)

(defcore "ns-unmap" (2 2) (ns symbol)
  (let* ((owner (namespace-binding-name (namespace-object ns))) (name (local-symbol-name symbol))
         (key (qualified-name owner name)) (index (gethash key *vars*)))
    (when index (remhash index *vars*) (remhash key *vars*))
    ;; An implicit clojure.core referral must not reappear after removal.
    (setf (gethash key *namespace-refers*) :unmapped))
  nil)

(defun detach-namespace (name)
  (let ((size (length name)))
    (when (equal name "clojure.core")
      (raise-clj :state "Cannot remove clojure.core"))
    (flet ((owned (key)
             (and (stringp key) (eql size (position #\/ key)) (string= name key :end2 size))))
      (with-registry-lock
        (let ((ns (gethash name *namespaces*)))
          (when ns
            (when (member (clj-namespace-load-state ns) '(:loading :declared))
              (raise-clj :state "Cannot remove ~A while loading it" name))
            ;; Existing Var references keep their roots and original owner.
            ;; Detach both indexes and the name-based mappings together so
            ;; a later require of the same name creates fresh identities.
            (let ((keys (loop for key being the hash-keys of *vars* when (owned key) collect key)))
              (dolist (key keys)
                (remhash (gethash key *vars*) *vars*)
                (remhash key *vars*)))
            (loop for key being the hash-keys of *namespace-aliases* using (hash-value target)
                  when (or (owned key) (equal target name)) do (remhash key *namespace-aliases*))
            (loop for key being the hash-keys of *namespace-refers* using (hash-value target)
                  do (cond ((owned key) (remhash key *namespace-refers*))
                           ((owned target) (setf (gethash key *namespace-refers*) :unmapped))))
            (remhash name *namespaces*))
          ns)))))

(defcore "remove-ns" (1 1) (symbol)
  (let* ((name (local-symbol-name symbol)) (ns (detach-namespace name)))
    ;; The next submission must not recreate the namespace just removed.
    ;; Do not change a conveyed binding owned by another thread.
    (when (and ns (equal name *current-namespace*))
      (let* ((var (var-at "clojure.core/*ns*")) (cell (assoc var *var-bindings*)))
        (if (and cell (not (member cell *conveyed-bindings* :test #'eq)))
            (set-bound-var var (intern-namespace "user"))
            (setf *current-namespace* "user"))))
    ns))

(defcore "in-ns" (1 1) (symbol)
  (let ((ns (intern-namespace (local-symbol-name symbol))))
    (set-bound-var (var-at "clojure.core/*ns*") ns)))

(defcore "find-keyword" (1 2) (name &optional (local nil supplied))
  (let* ((sym (cond (supplied (construct-name :symbol name local t))
                    ((or (stringp name) (named-value-p name)) (construct-name :symbol name nil nil))))
         (text (and sym (named-value-text sym))) (split (and sym (named-value-separator sym))))
    (when text
      (gethash (if (eql split (namespace-separator text)) text (cons split text)) *keywords*))))

(defun qualified-symbol-text (symbol)
  (let ((name (require-symbol-text symbol)))
    (unless (and (named-value-separator symbol)
                 (eql (named-value-separator symbol) (namespace-separator name)))
      (raise-clj :argument "Expected a namespace-qualified symbol, got ~A" name))
    name))

(defcore "find-var" (1 1) (symbol)
  (let* ((name (qualified-symbol-text symbol)) (owner (subseq name 0 (position #\/ name))))
    (unless (gethash owner *namespaces*) (raise-clj :resolution "No such namespace ~A" owner))
    (find-var name)))

(defcore "requiring-resolve" (1 1) (symbol)
  (let ((name (qualified-symbol-text symbol)))
    ;; A failed initializer can already have interned this Var.
    (require-namespace (subseq name 0 (position #\/ name)))
    (find-var name)))
(defcore "var?" (1 1) (value) (clj-bool (clj-var-p value)))
(defcore "var-get" (1 1) (var) (var-value (require-var var)))

(defcore "intern" (2 3) (ns name &optional (value nil supplied))
  (let* ((owner (namespace-binding-name (namespace-object ns))) (text (require-symbol-text name)))
    (when (named-value-separator name) (raise-clj :argument "Cannot intern a namespace-qualified symbol"))
    (let ((var (intern-var (qualified-name owner text))))
      (when supplied (bind-var-root var value nil))
      (when (value-meta name) (setf (reference-state-meta (clj-var-state var)) (value-meta name)))
      var)))

(defun resolved-var (namespace env symbol)
  (let ((name (require-symbol-text symbol)))
    (unless (or (and env (nth-value 1 (value-lookup env symbol)))
                (not (eql (named-value-separator symbol) (namespace-separator name))))
      (find-var (resolve-qualified name namespace)))))

(defcore "resolve" (1 2) (arg &optional (symbol nil supplied))
  (resolved-var *current-namespace* (when supplied arg) (if supplied symbol arg)))

(defcore "ns-resolve" (2 3) (ns arg &optional (symbol nil supplied))
  (resolved-var (namespace-binding-name (namespace-object ns))
                (when supplied arg) (if supplied symbol arg)))

(defun var-metadata (var)
  (unless (clj-var-namespace var)
    (return-from var-metadata (reference-state-meta (clj-var-state var))))
  (let* ((qualified (clj-var-qualified-name var)) (slash (position #\/ qualified))
         (meta (assoc-pair (reference-state-meta (clj-var-state var)) (keyword-value "ns")
                           (clj-var-namespace var))))
    (setf meta (assoc-pair meta (keyword-value "name") (%name :symbol (subseq qualified (1+ slash)))))
    (if (clj-var-macro-p var) (assoc-pair meta (keyword-value "macro") t) meta)))

(defcore "bound?" (0 nil) (&rest vars)
  (dolist (var vars t)
    (require-var var)
    (unless (or (not (unbound-root-p (clj-var-root var))) (assoc var *var-bindings*))
      (return :false))))

(defcore "thread-bound?" (0 nil) (&rest vars)
  (clj-bool (every (lambda (var) (assoc (require-var var) *var-bindings*)) vars)))

(defun set-bound-var (var value)
  (require-var var)
  (validate-reference (reference-state-validator (clj-var-state var)) value)
  (let ((binding (assoc var *var-bindings*)))
    (unless binding (raise-clj :state "No thread binding for ~A" (clj-var-qualified-name var)))
    (when (member binding *conveyed-bindings* :test #'eq)
      (raise-clj :state "Cannot set ~A from a different thread" (clj-var-qualified-name var)))
    (when (eq var (gethash 'miriclj.user::|clojure.core/*ns*| *vars*))
      (setf *current-namespace* (namespace-binding-name value)))
    (setf (cdr binding) value)))

(defcore-forward "var-set" (2 2) set-bound-var)

(defun shift-repl-history (value)
  (let ((one (var-at-key 'miriclj.user::|clojure.core/*1|))
        (two (var-at-key 'miriclj.user::|clojure.core/*2|))
        (three (var-at-key 'miriclj.user::|clojure.core/*3|)))
    (set-bound-var three (var-value two))
    (set-bound-var two (var-value one))
    (set-bound-var one value)))

(defun binding-pairs (map)
  (unless (map-value-p map) (raise-clj :type "Expected a map of Vars to values"))
  (loop for cursor = (seq-value map) then (seq-next cursor) while cursor
        for entry = (seq-first cursor) collect (cons (require-var (entry-part entry 0)) (entry-part entry 1))))

(defun validate-bindings (pairs)
  ;; Each entry is a fresh mutable cell. Outer cells stay live through nested
  ;; bindings of other Vars. Validators run in the calling environment.
  (dolist (pair pairs)
    (let ((var (car pair)))
      (unless (clj-var-dynamic-p var)
        (raise-clj :state "Cannot dynamically bind non-dynamic Var ~A" (clj-var-qualified-name var)))
      (validate-reference (reference-state-validator (clj-var-state var)) (cdr pair))))
  (dolist (pair pairs) (mark-var-bound (car pair)))
  pairs)

(defcore "push-thread-bindings" (1 1) (map)
  (let* ((pairs (validate-bindings (binding-pairs map)))
         (ns (assoc (gethash 'miriclj.user::|clojure.core/*ns*| *vars*) pairs))
         (name (when ns (namespace-binding-name (cdr ns))))
         (bindings (append pairs *var-bindings*)))
    (push (cons *var-bindings* (when ns *current-namespace*)) *pushed-bindings*)
    (setf *var-bindings* bindings)
    (when ns (setf *current-namespace* name)))
  nil)

(defun pop-binding-frame ()
  (unless *pushed-bindings* (raise-clj :state "No matching push-thread-bindings"))
  (let ((frame (pop *pushed-bindings*)))
    (setf *var-bindings* (car frame))
    (when (cdr frame) (setf *current-namespace* (cdr frame))))
  nil)

(defcore-forward "pop-thread-bindings" (0 0) pop-binding-frame)

(defmacro with-binding-scope (&body body)
  ;; A low-level pop cannot remove a caller's scoped BINDING. Also unwind
  ;; a forgotten push on error, including the compiler's namespace cursor.
  `(let ((*pushed-bindings* nil))
     (unwind-protect (progn ,@body)
       (loop while *pushed-bindings* do (pop-binding-frame)))))

(defun call-with-binding-cells (pairs thunk)
  ;; A resumed binding brings its existing cells above the caller's live
  ;; bindings. Use the current *ns* cell, which SET! may have changed.
  (let ((*var-bindings* (append pairs *var-bindings*))
        (ns (assoc (gethash 'miriclj.user::|clojure.core/*ns*| *vars*) pairs)))
    (flet ((run () (with-binding-scope (invoke-value-0 thunk))))
      (if ns
          (let ((*current-namespace* (namespace-binding-name (cdr ns)))) (run))
          (run)))))

(defun call-with-var-bindings (pairs thunk)
  (call-with-binding-cells (validate-bindings pairs) thunk))

(defun invoke-with-bindings (map thunk)
  (call-with-var-bindings (binding-pairs map) thunk))

(defcore "get-thread-bindings" (0 0) ()
  (loop with map = (%collection :map #()) for (var . value) in (reverse *var-bindings*)
        do (setf map (assoc-pair map var value)) finally (return map)))

(defcore "with-redefs-fn" (2 2) (map thunk)
  (let* ((pairs (binding-pairs map))
         (saved (loop for (var) in pairs collect (cons var (clj-var-root var)))))
    (unwind-protect
         (progn
           (dolist (pair pairs) (bind-var-root (car pair) (cdr pair) nil))
           (invoke-value-0 thunk))
      (dolist (pair saved) (bind-var-root (car pair) (cdr pair) nil)))))

(defun compile-error-at (form message &rest arguments)
  (let* ((*diagnostic-form* form)
         (*diagnostic-message* (apply #'format nil message arguments))
         (*diagnostic-phase* (if (member *diagnostic-phase* '(:read-source :macroexpansion :compilation))
                                 *diagnostic-phase* :compile-syntax-check)))
    (raise-clj :compile "~A:~D:~D: ~A" (form-file form) (form-line form) (form-column form)
               *diagnostic-message*)))

(defun syntax-error-at (kind form message &rest arguments)
  (let ((*diagnostic-kind* kind))
    (apply #'compile-error-at form message arguments)))

(defun region-option (form meta key inherited)
  (when meta
    (multiple-value-bind (value present) (value-lookup meta (keyword-value key))
      (when present
        (unless (member value '(t :false))
          (compile-error-at (or form (make-form :file "<eval>" :line 1 :column 1))
                            ":~A requires true or false" key))
        (return-from region-option (eq value t)))))
  inherited)

(defun expression-option (form expanded key inherited)
  (let ((policy (region-option form (form-meta form) key inherited)))
    (if (eq expanded form) policy (region-option expanded (form-meta expanded) key policy))))

(defun namespace-option (form key &optional inherited)
  (let ((namespace (gethash *current-namespace* *namespaces*)))
    (region-option form (and namespace (clj-namespace-meta namespace)) key inherited)))

(defun effective-debug-region (form)
  ;; Apply the compiler default before local overrides. A nested false
  ;; must still suppress lexical inspection and excerpts at DEBUG 3.
  (if (member *debug-region* '(:namespace :step))
      (namespace-option form "miriclj/debug"
        (cond ((eql 3 (miricl-compiler::compiler-primitive 33 nil)) t)
              ((eq *debug-region* :step) :step)))
      *debug-region*))

(defun source-debug-level ()
  ;; :STEP is the HIR worksheet's execution mode. It enables lexical
  ;; inspection without changing the amount of source kept with a closure.
  (max miriclj.hir::*ordinary-debug-level*
       (cond ((eq *debug-region* t) 3) ((eq *native-disassembly* t) 2) (t 0))))

(defun anonymous-name (name form)
  (if (plusp (source-debug-level))
      (format nil "~A@~D:~D" name (form-line form) (form-column form))
      name))

(defun token-is (form kind spelling)
  (and form (eq (form-kind form) kind) (equal (form-value form) spelling)))

(defun operator-name (form)
  (when (and (eq (form-kind form) :list) (form-value form))
    (let ((operator (first (form-value form))))
      (when (eq (form-kind operator) :symbol) (form-value operator)))))

(defun lexical-binding (name environment)
  (and environment (assoc (existing-symbol-key name) environment)))

(defun binding-name (form)
  (unless (and (eq (form-kind form) :symbol) (not (find #\/ (form-value form))))
    (syntax-error-at :binding form "Expected an unqualified binding name"))
  (symbol-key (form-value form)))

(defun check-arity (form args minimum &optional (maximum minimum))
  (unless (and (>= (length args) minimum) (or (null maximum) (<= (length args) maximum)))
    (syntax-error-at :arity form "Wrong number of operands for ~A. Expected ~A, got ~D"
                     (operator-name form)
                     (cond ((null maximum) (format nil "at least ~D" minimum))
                           ((= minimum maximum) minimum)
                           (t (format nil "~D to ~D" minimum maximum)))
                     (length args))))

(defun check-var-access (var form)
  (when var
    (let* ((qualified (clj-var-qualified-name var))
           (meta (reference-state-meta (clj-var-state var))))
      (when (and meta (truthy-p (value-get meta (keyword-value "private")))
                 (not (string= *current-namespace* qualified :end2 (position #\/ qualified))))
        (syntax-error-at :private-var form "Var ~A is private" qualified)))))

(defun known-var-key (form &optional var-quote environment)
  (unless (eq (form-kind form) :symbol) (compile-error-at form "Expected a Var name"))
  (let* ((qualified (resolve-qualified (form-value form)))
         (key (gethash qualified *vars*))
         (var (and key (gethash key *vars*))))
    (unless (or var (member qualified *pending-names* :test #'equal))
      (resolution-error form (unless var-quote environment)))
    (unless var-quote (check-var-access var form))
    ;; A forward reference can acquire its literal key before declarations
    ;; commit. The resulting code still looks up the Var in the live registry.
    (values (or key (symbol-key qualified)) var)))

(defun constant-hir (value) (miriclj.hir::hir-constant value))
(defun named-hir (name &rest args) (miriclj.hir::call-named name args))

(defun lower-var-read (operand location linked)
  (let* ((binder (unless *debug-region*
                   (or *bind-loop-call* (unless linked *bind-captured-call*))))
         (held (when binder
                 (funcall binder operand (if linked 'clj-var-root-cell 'pending-var-location) t))))
    (flet ((ordinary () (named-hir (if linked 'linked-root 'read-var-key) location))
           (miss () (constant-hir nil)))
      (unless held (return-from lower-var-read (ordinary)))
      ;; A pending reference must still follow the key. Read the candidate
      ;; before checking eligibility and the live mapping, so an unmapped
      ;; Var cannot supply a subsequently changed root. Require a live
      ;; owner so a bound or absent location skips the speculative lookup
      ;; and cannot match NIL from a missing key.
      (let* ((value (unless linked (named-hir 'car held)))
             (registry (miriclj.hir::hir-read-variable '*vars* nil))
             (primary (named-hir 'eq registry (miriclj.hir::hir-read-variable '*primary-vars* nil)))
             (owner (unless linked
                      (miriclj.hir::conditional primary (lambda () (named-hir 'cdr held)) #'miss))))
        (miriclj.hir::conditional
          (if linked primary
              (miriclj.hir::conditional owner
                (lambda () (named-hir 'eq owner (named-hir 'gethash location registry)))
                #'miss))
          (lambda () (if linked (named-hir 'car held) value)) #'ordinary)))))

(defun lower-var-reference (key var &optional quoted)
  ;; Observe the actual operand. A pending name follows future mappings,
  ;; whereas a linked Var keeps its identity even after ns-unmap.
  (let* ((linked (and var (eq *vars* *primary-vars*)
                      (not (member (symbol-name key) *pending-names* :test #'equal))))
         (operand (if linked var key))
         (location (constant-hir operand)))
    (when *xref-hook* (funcall *xref-hook* :var operand))
    (cond (quoted (named-hir (if linked 'linked-var 'var-at-key) location))
          ((and linked (clj-var-dynamic-p var)) (named-hir 'var-value (named-hir 'linked-var location)))
          (t (lower-var-read operand location linked)))))

(defun lower-var-object (form &optional quoted)
  (multiple-value-bind (key var) (known-var-key form quoted)
    (lower-var-reference key var t)))

(defun exprs (forms environment)
  (mapcar (lambda (form) (lower-expression form environment nil)) forms))

(defun lower-body (forms environment tail)
  (let ((result nil))
    (loop for rest on forms do
      (setq result (lower-expression (car rest) environment (and tail (null (cdr rest))))))
    (if forms result (constant-hir nil))))

(defun emit-data (kind values)
  (case kind
    (:list (if values (named-hir 'list-wrapper (miriclj.hir::call-named 'list values))
               (miriclj.hir::hir-read-variable '*empty-list* nil)))
    (:vector (named-hir 'fresh-vector (miriclj.hir::call-named 'vector values)))
    (otherwise (named-hir 'make-data (constant-hir kind) (miriclj.hir::call-named 'list values)))))

(defun seq-to-map-for-destructuring (value)
  (let* ((items (flat-list-items value)) (size (and items (length items))))
    ;; An even rest list already has the constructor's pair order.
    (if (and size (evenp size))
        (array-map-from-even-pairs items size nil)
        (let* ((cursor (seq-value value)) (second (seq-next cursor)) (pairs nil))
          (cond ((null cursor) (%collection :map #()))
                ((null second) (values (seq-first cursor)))
                (t (loop while cursor do
                     (let ((key (seq-first cursor)))
                       (if second
                           (progn (push key pairs) (push (seq-first second) pairs))
                           ;; A trailing map (or map entry) is conjoined after all
                           ;; explicit pairs, so its values win on duplicate keys.
                           (loop for entry in (data-items (conj-one (%collection :map #()) key)) do
                             (push (entry-part entry 0) pairs) (push (entry-part entry 1) pairs))))
                     (setf cursor (seq-next second) second (seq-next cursor)))
                   (array-map-from-pairs (nreverse pairs))))))))

(defcore-forward "seq-to-map-for-destructuring" (1 1 t) seq-to-map-for-destructuring)

(defun binding-call (name &rest args)
  (make-data :list (cons (%name :symbol name) args)))

(defun binding-temp (prefix)
  (%name :symbol (symbol-name (gensym prefix))))

(defun binding-short-name (name)
  (subseq (named-value-text name) (1+ (or (named-value-separator name) -1))))

(defun binding-symbol-p (value)
  (and (named-value-p value) (eq :symbol (named-value-kind value))))

(defun map-binding-entries (pattern origin)
  (let ((entries (without-keys pattern (list (keyword-value "as") (keyword-value "or")) :map)))
    (dolist (entry (data-items pattern))
      (let* ((key (entry-part entry 0))
             (directive (and (named-value-p key) (eq :keyword (named-value-kind key))
                             (binding-short-name key))))
        (when (member directive '("keys" "syms" "strs") :test #'equal)
          (let ((bindings (entry-part entry 1)))
            (unless (kindp bindings :vector) (compile-error-at origin "Expected a binding vector after ~A" (pr-value key)))
            (setf entries (dissoc-key entries key))
            (dolist (binding (data-items bindings))
              (unless (named-value-p binding) (compile-error-at origin "Expected a name in ~A" (pr-value key)))
              (let* ((name (binding-short-name binding))
                     (owner (if (named-value-separator key) key binding))
                     (namespace (when (named-value-separator owner)
                                  (subseq (named-value-text owner) 0 (named-value-separator owner))))
                     (lookup (cond ((equal directive "keys") (construct-name :keyword namespace name t))
                                   ((equal directive "syms") (binding-call "quote" (construct-name :symbol namespace name t)))
                                   (t (pr-value binding)))))
                (setf entries (assoc-pair entries binding lookup))))))))
    entries))

(defun expand-binding-pattern (pattern init emit origin &optional origins)
  ;; EMIT consumes ordinary Clojure symbol/expression pairs in let* order.
  ;; The initial expression is opaque, including an already-evaluated HIR value.
  (labels ((walk (binding value depth)
             (when (> depth 128) (compile-error-at origin "Binding pattern nesting limit exceeded"))
             (cond
               ((binding-symbol-p binding) (funcall emit binding value))
               ((kindp binding :vector)
                (let* ((items (data-items binding)) (vec (binding-temp "vec__"))
                       (amp (%name :symbol "&")) (as (keyword-value "as"))
                       (cursor (when (member amp items :test #'value-equal) (binding-temp "seq__")))
                       (head (when cursor (binding-temp "first__"))) (restp nil))
                  (funcall emit vec value)
                  (when cursor (funcall emit cursor (binding-call "clojure.core/seq" vec)))
                  (loop for n from 0 while items for item = (pop items) do
                    (cond ((value-equal item as)
                           (unless (and items (null (cdr items)) (binding-symbol-p (car items))
                                        (null (named-value-separator (car items))))
                             (compile-error-at origin "Expected a final binding after :as"))
                           (walk (pop items) vec (1+ depth)))
                          (restp (compile-error-at origin "Only :as can follow a rest binding"))
                          ((value-equal item amp)
                           (unless (and items (not (value-equal (first items) amp)))
                             (compile-error-at origin "Missing rest binding"))
                           (walk (pop items) cursor (1+ depth))
                           (setf restp t))
                          (cursor
                           (funcall emit head (binding-call "clojure.core/first" cursor))
                           (funcall emit cursor (binding-call "clojure.core/next" cursor))
                           (walk item head (1+ depth)))
                          (t (walk item (binding-call "clojure.core/nth" vec n nil) (1+ depth)))))))
               ((kindp binding :map)
                (let ((map (binding-temp "map__")) (as (value-get binding (keyword-value "as")))
                      (defaults (value-get binding (keyword-value "or"))))
                  (when defaults
                    (unless (kindp defaults :map) (compile-error-at origin "Expected map after :or"))
                    (dolist (entry (data-items defaults))
                      (let ((key (entry-part entry 0)))
                        (unless (and (binding-symbol-p key) (null (named-value-separator key)))
                          (compile-error-at origin "Expected a local name in :or defaults")))))
                  (funcall emit map value)
                  (funcall emit map (binding-call "if" (binding-call "clojure.core/seq?" map)
                                      (binding-call "clojure.core/seq-to-map-for-destructuring" map) map))
                  (when as
                    (unless (and (binding-symbol-p as) (null (named-value-separator as)))
                      (compile-error-at origin "Expected a local name after :as"))
                    (funcall emit as map))
                  (dolist (entry (data-items (map-binding-entries binding origin)))
                    (let* ((b (entry-part entry 0)) (key (entry-part entry 1))
                           (local (if (named-value-p b)
                                      (%name :symbol (binding-short-name b) (value-meta b) nil) b)))
                      (when (and origins (gethash b origins) (< (hash-table-count origins) 4096))
                        (setf (gethash local origins) (gethash b origins)))
                      (multiple-value-bind (default present) (value-lookup defaults local)
                        (walk local (if present (binding-call "clojure.core/get" map key default)
                                        (binding-call "clojure.core/get" map key))
                              (1+ depth)))))))
               (t (compile-error-at origin "Invalid binding pattern ~A" (pr-value binding))))))
    (walk pattern init 0)))

(defcore "destructure" (1 1) (bindings)
  (let ((pairs (data-items bindings)) (flat nil)
        (origin (make-form :file "destructure" :line 1 :column 1)))
    (if (loop for (pattern . tail) on pairs by #'cddr while tail
              always (binding-symbol-p pattern))
        bindings
        (progn
          (loop for rest on pairs by #'cddr while (cdr rest) do
            (expand-binding-pattern (first rest) (second rest)
              (lambda (name expr) (push name flat) (push expr flat)) origin))
          (vector-value (nreverse flat))))))

(defun bind-pattern (pattern value environment)
  (if (eq :symbol (form-kind pattern))
      (bind-local (binding-name pattern) value environment pattern)
      (let* ((origins (make-hash-table :test 'eq))
             (code (let ((*argument-origins* origins)) (quoted-value pattern)))
             (*diagnostic-kind* :destructuring))
        (expand-binding-pattern code value
          (lambda (name expr)
            (let* ((*diagnostic-kind* nil)
                   (binding (binding-name (value-form name pattern origins)))
                   (init (if (eq expr value) value
                             (lower-expression (value-form expr pattern origins) environment nil))))
              ;; Compiler temporaries have no user binding occurrence.
              (setf environment (bind-local binding init environment (gethash name origins)))))
          pattern origins)
        environment)))

(defun speed-priority-p ()
  ;; Use this payload's policy even during a surrounding CL inline expansion.
  (let ((miricl-compiler::*hir-inline-growth-policy* nil))
    (plusp (miricl-compiler::hir-inline-limit :priority))))

(defun loop-call-binder (entry)
  (let* ((function miriclj.hir::*hir-function*)
         (dynamic miriclj.hir::*hir-dynamic*) (location miricl-compiler::*hir-location*)
         (speed (speed-priority-p))
         (reads (if speed 4 1)) (locations nil) (sites 4))
    (lambda (owner worker &optional var-read)
      ;; Charge the open preheader once per location. Every use still
      ;; reads the root and checks the live registry in its own block.
      ;; Positional calls have their own budget and private locals.
      (when (and *recurrence* (eq function miriclj.hir::*hir-function*))
        (let ((miriclj.hir::*hir-block* entry))
          (if var-read
              (or (loop for item in locations
                        when (and (eq owner (first item)) (eq worker (second item)))
                          return (cddr item))
                  (when (plusp reads)
                    (let* ((miriclj.hir::*hir-dynamic* dynamic) (miriclj.hir::*hir-origin* nil)
                           (miricl-compiler::*hir-location* location)
                           (cell (named-hir worker (constant-hir owner))))
                      ;; Reusing a pending key duplicates its full mapping
                      ;; guard at each read, even after the first binding.
                      (when (or speed (eq worker 'clj-var-root-cell))
                        (push (list* owner worker cell) locations))
                      (decf reads)
                      cell)))
              (when (plusp sites)
                (decf sites)
                (miriclj.hir::bind-value owner (constant-hir nil)
                  (miriclj.hir::bind-value worker (constant-hir nil) nil)))))))))

(defun recurrent-body (patterns values environment emitter &optional loop-p)
  (let* ((entry miriclj.hir::*hir-block*)
         (block (miriclj.hir::hir-new-block))
         ;; Only the backedge writes these private cells. Bind source names
         ;; anew below so an escaping closure keeps its own iteration's values.
         (slots (loop for value in values collect
                  (miriclj.hir::bind-value (gensym) value nil)))
         (*recurrence-site* miriclj.hir::*hir-origin*)
         (*recurrence* (cons block slots))
         (miriclj.hir::*private-capture-reads* miriclj.hir::*private-capture-reads*)
         (*bind-loop-call*
           (when (and loop-p (not *debug-region*)) (loop-call-binder entry))))
    (setq miriclj.hir::*hir-block* block)
    (miriclj.hir::hir-emit :poll nil nil nil :control)
    ;; All raw arguments are in scope before parameter destructuring. A loop
    ;; with patterns subsequently binds its inner let in source order.
    (let ((arguments (loop for slot in slots collect
                       (miriclj.hir::hir-read-variable (caar slot) slot)))
          (mixed (some (lambda (p) (not (eq (form-kind p) :symbol))) patterns)))
      (loop for p in patterns for v in arguments when (eq (form-kind p) :symbol) do
        (setf environment (bind-pattern p v environment)))
      (when mixed
        (let ((raw environment))
          (loop for p in patterns for v in arguments do
            (cond ((not (eq (form-kind p) :symbol)) (setf environment (bind-pattern p v environment)))
                  (loop-p (setf environment (bind-pattern p
                           (miriclj.hir::hir-read-variable (binding-name p) raw) environment))))))))
    ;; Leave the preheader open until the body has requested its locals.
    (prog1 (funcall emitter environment)
      (let ((miriclj.hir::*hir-block* entry))
        (miriclj.hir::hir-terminate :jump nil (list block))))))

(defun lower-let (form args environment tail loop-p)
  (check-arity form args 1 nil)
  (let ((bindings (first args)) (values nil) (patterns nil) (outer environment))
    (unless (and (eq (form-kind bindings) :vector) (evenp (length (form-value bindings))))
      (syntax-error-at :binding bindings "Expected a vector of binding and value pairs"))
    (loop for (pattern init) on (form-value bindings) by #'cddr do
      (let ((value (lower-expression init environment nil)))
        (push pattern patterns) (push value values)
        (setq environment (bind-pattern pattern value environment))))
    (if loop-p
        (let ((scope (if (some (lambda (p) (not (eq :symbol (form-kind p)))) patterns) environment outer)))
          (recurrent-body (nreverse patterns) (nreverse values) scope
            (lambda (env) (lower-body (rest args) env t)) t))
        (lower-body (rest args) environment tail))))

(defun parse-parameters (params)
  (unless (eq (form-kind params) :vector) (syntax-error-at :arity params "Expected a parameter vector"))
  (let* ((items (form-value params))
         (rest (position-if (lambda (f) (token-is f :symbol "&")) items)))
    (when (and rest (or (/= (length items) (+ rest 2))
                        (token-is (car (last items)) :symbol "&")))
      (syntax-error-at :arity params "Expected one binding after &"))
    (let* ((patterns (if rest (append (subseq items 0 rest) (last items)) items))
           (symbols (mapcar (lambda (f) (if (eq (form-kind f) :symbol) (binding-name f)
                                           (gensym "ARG"))) patterns)))
      ;; Clojure binds parameters in order. Preserve a distinct argument slot
      ;; for a shadowed name, including when a RECUR supplies new values.
      (values patterns
              (loop for (name . later) on symbols
                    collect (if (member name later) (gensym (symbol-name name)) name))
              (or rest (length items)) rest))))

(defun function-body-forms (params body)
  (let* ((conditions (if (and (cdr body) (eq :map (form-kind (first body))))
                         (pop body)
                         (when (form-meta params) (value-form (form-meta params) params))))
         (pre nil) (post nil))
    (loop for (key tests) on (and conditions (form-value conditions)) by #'cddr
          when (or (token-is key :keyword "pre") (token-is key :keyword "post")) do
      (unless (member (form-kind tests) '(:list :vector))
        (compile-error-at tests "Expected a sequence of function conditions"))
      (let ((checks (loop for test in (form-value tests) collect
                      (macro-call test "clojure.core/assert" test))))
        (if (token-is key :keyword "pre") (setf pre checks)
            (setf post (cons t checks)))))
    (when post
      (let* ((result (derived-form params :symbol "%"))
             (bindings (derived-form params :vector (list result (apply #'macro-call params "do" body)))))
        (setf body (list (apply #'macro-call params "let*" bindings (append (cdr post) (list result)))))))
    (append pre body)))

(defun captured-call-binder (environment)
  ;; Select once where FN* creates the closure. Its arities can share a
  ;; lexical worker or a pending Var location, never a pending Var's value.
  (unless *debug-region*
    (let* ((outer miriclj.hir::*hir-function*) (block miriclj.hir::*hir-block*)
           (dynamic miriclj.hir::*hir-dynamic*) (location miricl-compiler::*hir-location*)
           (room (if (speed-priority-p) 6 3))
           (entries nil))
      (lambda (binding selector &optional var-read)
        ;; Exclude helper closures, parameters and shadowing bindings.
        (when (and (eq outer (miricl-compiler::hir-function-parent miriclj.hir::*hir-function*))
                   (or var-read
                       (and (eq binding (assoc (car binding) environment))
                            (not (miricl-compiler::hir-binding-special-p (cdr binding)))
                            (not (miricl-compiler::hir-binding-assigned-p (cdr binding))))))
          (let ((scope (loop for entry in entries
                             when (and (eq binding (first entry)) (eq selector (second entry)))
                               return (cddr entry))))
            ;; The parent block is still open until the child is complete.
            (when (and (null scope) (plusp room))
              (let* ((miriclj.hir::*hir-function* outer) (miriclj.hir::*hir-block* block)
                     (miriclj.hir::*hir-dynamic* dynamic) (miriclj.hir::*hir-origin* nil)
                     (miricl-compiler::*hir-location* location)
                     (value (if var-read (constant-hir binding)
                                (miriclj.hir::hir-read-variable (car binding) environment))))
                (setf scope (miriclj.hir::bind-value (gensym) (named-hir selector value) nil))
                (push (list* binding selector scope) entries)
                (decf room)))
            (when scope (miriclj.hir::read-private-capture scope))))))))

(defun async-hint-p (form)
  (and form (form-meta form) (truthy-p (value-get (form-meta form) (keyword-value "async")))))

(defun function-signatures (form args)
  ;; A forward call to a later signature can select a fixed worker even
  ;; when an earlier variadic worker accepts the same number of operands.
  (let ((entries nil) (counts nil) (variadic nil))
    (flet ((add (signature parts)
             (let ((params (car parts)))
               (when (async-hint-p params)
                 (compile-error-at params "Place ^:async on fn or the function name, not a parameter vector"))
               (multiple-value-bind (patterns parameters count rest) (parse-parameters params)
                 (when (> count 20)
                   (syntax-error-at :arity params "A function accepts at most 20 required parameters"))
                 (when (or (and rest variadic) (and (not rest) (member count counts)))
                   (syntax-error-at :arity signature "Duplicate function arity"))
                 (if rest (setq variadic count) (push count counts))
                 (push (list count rest params (cdr parts) patterns parameters) entries)))))
      (cond ((null args) (compile-error-at form "Missing function signature"))
            ((eq (form-kind (first args)) :vector) (add form args))
            (t (dolist (signature args)
                 (when (async-hint-p signature)
                   (compile-error-at signature "Place ^:async on fn or the function name for all arities"))
                 (unless (and (eq (form-kind signature) :list) (form-value signature))
                   (compile-error-at signature "Invalid function signature"))
                 (add signature (form-value signature))))))
    (when (and variadic (some (lambda (n) (> n variadic)) counts))
      (syntax-error-at :arity form "Fixed arity exceeds variadic required arity"))
    (nreverse entries)))

(defun lower-arity (name signature environment &optional single-name callback)
  (destructuring-bind (count rest params body patterns parameters) signature
    (let* ((*diagnostic-arity* (format nil "~D~A" count (if rest "+" "")))
           ;; In particular, lazy sequence thunks generally run only once.
           (*bind-captured-call* (when parameters *bind-captured-call*))
           (receiver nil)
           (worker
             (miriclj.hir::closure name parameters
               (lambda ()
                 ;; Only this-as requests this lexical slot. Install it once
                 ;; in the preheader, outside recur and any helper closures
                 ;; generated by try. Each nested fn has its own slot.
                 (let* ((owner miriclj.hir::*hir-function*)
                        (*javascript-this*
                          (lambda ()
                            (unless receiver
                              (let ((miriclj.hir::*hir-function* owner)
                                    (miriclj.hir::*hir-block* (miriclj.hir::hir-function-entry owner))
                                    (miriclj.hir::*hir-dynamic* (miriclj.hir::hir-function-environment owner))
                                    (miricl-compiler::*hir-location* nil)
                                    (miriclj.hir::*hir-origin* nil))
                                (setf receiver (miriclj.hir::bind-value 'receiver
                                                 (named-hir 'take-javascript-receiver) nil))))
                            (miriclj.hir::hir-read-variable 'receiver receiver))))
                   (recurrent-body patterns
                     (loop for i below (length parameters) collect (miriclj.hir::argument i))
                     environment (lambda (env) (lower-body (function-body-forms params body) env t))))))))
      ;; Wrap each entry before installing it so direct, variadic and Var
      ;; calls use the same async boundary. RECUR stays inside the worker.
      (when *async-function* (setq worker (named-hir 'async-worker worker)))
      (let ((uses-receiver (not (null receiver))))
        (values (if single-name
                    (if callback
                        (funcall callback single-name worker uses-receiver)
                        (named-hir (if rest 'variadic-clj-function 'fixed-clj-function)
                                   single-name (constant-hir count) worker (constant-hir uses-receiver)))
                    worker)
                worker uses-receiver)))))

(defmacro name-clj-worker (name worker)
  ;; Attach the same debug name at creation without a separate worker call.
  (let ((label (gensym)) (entry (gensym)))
    `(let ((,label ,name) (,entry ,worker))
       #-miricl (declare (ignore ,label))
       #+miricl
       (when ,label (,(miricl-compiler::compiler-primitive 10 1 "%%DEBUGGER") 31 ,entry ,label))
       ,entry)))

(defun fixed-clj-function (name count worker receiver)
  (name-clj-worker name worker)
  (make-clj-function name (list (cons count worker)) nil count nil (when receiver (list count))))

(defun variadic-clj-function (name count worker receiver)
  (name-clj-worker name worker)
  (make-clj-function name nil worker count nil (when receiver (list :variadic))))

(defun dispatch-function (layout &rest workers)
  ;; LOWER-FN records (name limit . keys) in source order. A singleton
  ;; around a key marks an arity using THIS-AS. Only the local cursor
  ;; advances. The workers bound the walk even for a circular layout.
  (unless (consp layout) (raise-clj :compile "Missing function arity header"))
  (let* ((name (pop layout)) (limit (and (consp layout) (pop layout)))
         (fixed nil) (variadic nil) (receiver-arities nil))
    (unless (symbolp name) (raise-clj :compile "Expected a symbol in the function arity header"))
    (unless (typep limit '(integer 0 20))
      (raise-clj :compile "Expected an arity limit from 0 to 20 for ~A" name))
    (dolist (worker workers)
      (unless (consp layout) (raise-clj :compile "Missing arity key for ~A" name))
      (let ((key (pop layout)))
        (unless (functionp worker) (raise-clj :compile "Invalid arity worker for ~A" name))
        (when (consp key)
          (when (cdr key) (raise-clj :compile "Invalid receiver arity for ~A" name))
          (setf key (car key))
          (push key receiver-arities))
        (cond ((and (eq key :variadic) (null variadic)) (setf variadic worker))
              ((and (typep key '(integer 0 20)) (<= key limit) (not (assoc key fixed)))
               (push (cons key worker) fixed))
              (t (raise-clj :compile "Invalid or duplicate arity for ~A" name)))
        (name-clj-worker name worker)))
    (when layout (raise-clj :compile "Extra data after the arity keys for ~A" name))
    (unless (or variadic (assoc limit fixed))
      (raise-clj :compile "Missing worker at arity ~D for ~A" limit name))
    (make-clj-function name fixed variadic limit nil receiver-arities)))

(defun private-lazy-sequence (callable name worker receiver)
  ;; A replaced constructor may expose the thunk as an ordinary Clojure function.
  (if (eq callable #'lazy-sequence)
      (deferred-sequence (name-clj-worker name worker))
      (invoke-value-1 callable (fixed-clj-function name 0 worker receiver))))

(defun private-lazy-link (head callable name worker)
  ;; Only the original constructor guarantees a raw sequence tail.
  (if (eq callable #'lazy-sequence)
      (sequence-cons head (deferred-sequence (name-clj-worker name worker)))
      (cons-value head (invoke-value-1 callable (fixed-clj-function name 0 worker nil)))))

;; A walk retains its constructor Var and the source thunk's name. Each
;; application reads the constructor anew. Only the original constructor
;; gets the private pair. A replacement can retain and reinvoke a fresh
;; zero-argument Clojure function over exactly this turn's state.
(defun walk-sequence (context pull state)
  (let ((ctor (linked-root (car context))))
    (if (eq ctor #'lazy-sequence)
        (deferred-pull pull state)
        (private-lazy-sequence ctor (cdr context)
                               (lambda () (public-pull-result (funcall pull state))) nil))))

(defun walk-link (head context pull state)
  (let ((ctor (linked-root (car context))))
    (if (eq ctor #'lazy-sequence)
        (pull-link head pull state)
        (private-lazy-link head ctor (cdr context)
                           (lambda () (public-pull-result (funcall pull state)))))))

(defmacro with-sequence-pull ((pull state context) turn &body start)
  `(let ((,pull nil))
     (setf ,pull (name-clj-worker (cdr ,context) (lambda (,state) ,turn)))
     ,@start))

(defun repeated-sequence (context owner key item)
  (with-sequence-pull (pull x context)
    (let ((op (read-var-key key)))
      (if (eq op owner) (walk-link x context pull x) (ordinary-pull-result (invoke-value-1 op x))))
    (public-pull-result (walk-link item context pull item))))

(defun finite-repeated-sequence (context owner key count item)
  (labels ((start (pull n)
             (let ((n (checked-long-argument n)))
               (if (plusp n) (walk-link item context pull n) *empty-list*))))
    (with-sequence-pull (pull n context)
      (let ((op (read-var-key key)) (next (clj-decrement n)))
        (if (eq op owner) (start pull next) (ordinary-pull-result (invoke-value-2 op next item))))
      (public-pull-result (start pull count)))))

(defun iterated-sequence (context owner key f initial)
  (let ((step (unary-callable f)))
    (with-sequence-pull (pull x context)
      ;; ITERATE reads its operator before the callback.
      (let ((op (read-var-key key)) (y (funcall step x)))
        (if (eq op owner) (walk-link y context pull y) (ordinary-pull-result (invoke-value-2 op f y))))
      (public-pull-result (walk-link initial context pull initial)))))

(defun generated-sequence (context owner key f)
  (let ((step (nullary-callable f)))
    (with-sequence-pull (pull callback context)
      ;; REPEATEDLY reads its operator after the callback.
      (let ((x (funcall step)) (op (read-var-key key)))
        (if (eq op owner) (walk-link x context pull callback)
            (cons-value x (invoke-value-1 op callback))))
      (walk-sequence context pull f))))

(defun cycling-sequence (context coll)
  (let ((start (seq-value coll)))
    (if (truthy-p start)
        (with-sequence-pull (pull s context)
          (let* ((tail (clj-next s)) (next (if (truthy-p tail) tail start)))
            (walk-link (clj-first next) context pull next))
          (public-pull-result (walk-link (clj-first start) context pull start)))
        *empty-list*)))

(defun taken-sequence (context owner key count input)
  (with-sequence-pull (pull pair context)
    (let ((n (car pair)))
      (when (eq t (clj-positive n))
        (with-projected-cursor (s state packet) (cdr pair)
          ;; Read the live operator between FIRST and REST. A replacement
          ;; receives the actual tail, even at count one.
          (let* ((x (walk-first s state packet))
                 (op (read-var-key key))
                 (next (clj-decrement n))
                 (tail (walk-rest s state packet)))
            (if (eq op owner) (walk-link x context pull (cons next tail))
                (cons-value x (invoke-value-2 op next (public-walk-rest packet tail))))))))
    (walk-sequence context pull (cons count (ordinary-pull-result input)))))

(defun indexed-map-sequence (context f input)
  ;; The lexical WALK takes one item per demand even on chunked inputs.
  (let ((step (binary-callable f)))
    (with-sequence-pull (pull pair context)
      (with-projected-cursor (s state packet) (cdr pair)
        (let* ((index (car pair))
               (item (funcall step index (walk-first s state packet)))
               (next (clj-increment index))
               (tail (walk-rest s state packet)))
          (walk-link item context pull (cons next tail))))
      (walk-sequence context pull (cons 0 (ordinary-pull-result input))))))

(defun take-while-sequence (context owner key pred input)
  (let ((test (unary-callable pred)))
    (with-sequence-pull (pull source context)
      (with-projected-cursor (s state packet) source
        (let ((x (walk-first s state packet)))
          (when (truthy-p (funcall test x))
            (let ((op (read-var-key key)) (tail (walk-rest s state packet)))
              (if (eq op owner) (walk-link x context pull tail)
                  (cons-value x (invoke-value-2 op pred (public-walk-rest packet tail))))))))
      (walk-sequence context pull (ordinary-pull-result input)))))

(defun reductions-sequence (context owner key f initial input)
  (when (clj-reduced-p initial)
    (return-from reductions-sequence (list-wrapper (list (clj-reduced-value initial)))))
  (let ((step (binary-callable f)))
    (with-sequence-pull (pull pair context)
      (with-projected-cursor (s state packet) (cdr pair)
        ;; Capture REDUCTIONS before FIRST. Even a Reduced result is an
        ;; argument to that operator, so REST still runs before its test.
        (let* ((op (read-var-key key))
               (next (funcall step (car pair) (walk-first s state packet)))
               (tail (walk-rest s state packet)))
          (cond ((not (eq op owner))
                 (ordinary-pull-result (invoke-value-3 op f next (public-walk-rest packet tail))))
                ((clj-reduced-p next) (list-wrapper (list (clj-reduced-value next))))
                (t (walk-link next context pull (cons next tail))))))
      (public-pull-result (walk-link initial context pull (cons initial (ordinary-pull-result input)))))))

(defun bind-function-cell (name environment &optional source)
  ;; A named FN* or LETFN* may close over an uninitialized function cell.
  ;; Mark it before lowering any of the initializers, ahead of the write.
  (let ((scope (bind-local name (constant-hir nil) environment source)))
    (setf (miricl-compiler::hir-binding-assigned-p (cdar scope)) t)
    scope))

(defun invoke-positional-worker (worker rest arguments)
  ;; Arguments are already evaluated. Build the suffix only on the hit,
  ;; with the same empty rest convention as POSITIONAL-REST-CALL.
  (miriclj.hir::invoke worker
    (if rest
        (let ((tail (nthcdr rest arguments)))
          (append (subseq arguments 0 rest)
                  (list (if tail (emit-data :list tail) (constant-hir nil)))))
        arguments)))

(defun recursive-call-binder (name self environment signatures)
  (let* ((outer miriclj.hir::*hir-function*) (block miriclj.hir::*hir-block*)
         (dynamic miriclj.hir::*hir-dynamic*) (location miricl-compiler::*hir-location*)
         (short (symbol-name name)) (qualified (qualified-name *current-namespace* short))
         (local (and self (assoc name environment)))
         (speed (speed-priority-p))
         (room (if speed 6 3)) (sites (if speed 24 8))
         (owner nil) (entries nil))
    (flet ((cell ()
             (let ((miriclj.hir::*hir-function* outer) (miriclj.hir::*hir-block* block)
                   (miriclj.hir::*hir-dynamic* dynamic) (miriclj.hir::*hir-origin* nil)
                   (miricl-compiler::*hir-location* location))
               (bind-function-cell (gensym) nil)))
           (fetch (scope) (miriclj.hir::read-private-capture scope))
           (initialize (scope value) (miricl-compiler::hir-write-variable (caar scope) value scope)))
      (lambda (operator scope arity &optional (site miriclj.hir::*hir-function*))
        (cond
          ;; Publish the exact wrapped entries and owner of this creation.
          ((null operator)
           (when owner (initialize owner scope))
           (dolist (pair entries)
             (initialize (cdr pair) (cdr (assoc (car pair) arity)))))
          ;; The packaged producer needs this creation's public callable
          ;; even when no ordinary recursive site requests a worker.
          ((eq arity :owner)
           (when (and (not self) (eq outer (miricl-compiler::hir-function-parent site))
                      (equal operator short) (not (lexical-binding operator scope)))
             (unless owner (setf owner (cell)))
             (fetch owner)))
          ((and (plusp sites)
                (eq outer (miricl-compiler::hir-function-parent site))
                (or (equal operator short) (and (not self) (equal operator qualified)))
                (eq local (lexical-binding operator scope))
                (not (and local (miricl-compiler::hir-binding-special-p (cdr local)))))
           (let* ((rest (find-if #'second signatures))
                  (signature (or (find-if (lambda (s) (and (not (second s)) (= arity (first s)))) signatures)
                                 (and rest (>= arity (first rest)) rest)))
                  (worker (cdr (assoc signature entries))))
             (when (and signature (null worker) (plusp room))
               (when (and (not local) (not owner)) (setf owner (cell)))
               (setf worker (cell))
               (push (cons signature worker) entries)
               (decf room))
             (when worker
               (decf sites)
               (lambda (callable arguments ordinary)
                 ;; Defer the worker read until a hit. Misses only read
                 ;; the owner and retain the original positional dispatch.
                 (flet ((invoke () (invoke-positional-worker (fetch worker) (second signature) arguments)))
                   (if local (invoke)
                       (miriclj.hir::conditional (named-hir 'eq callable (fetch owner))
                         #'invoke ordinary))))))))))))

(defun lazy-recursive-binder (binder)
  ;; A lazy thunk may call its enclosing function long after creation.
  ;; Cross just this closure boundary, retaining the original binding and
  ;; live operator checks even if a replacement constructor saves the thunk.
  (let ((parent miriclj.hir::*hir-function*))
    (lambda (operator scope arity &optional (site miriclj.hir::*hir-function*))
      (when (eq parent (miricl-compiler::hir-function-parent site))
        (funcall binder operator scope arity parent)))))

(defun lower-fn (form args environment &optional callback definition initializer)
  (when (async-hint-p form)
    (compile-error-at form "Place ^:async on fn or the function name, not the whole form"))
  (when (and definition (async-hint-p (car (form-value form))))
    (compile-error-at form "Place ^:async on the function name after defn"))
  (let* ((head (car (form-value form)))
         (local (and args (eq (form-kind (first args)) :symbol) (pop args)))
         (self (and local (binding-name local)))
         (*async-function* (or (async-hint-p definition) (async-hint-p local)
                               (and (token-is head :symbol "fn*") (async-hint-p head))))
         (name (or self *definition-name* (symbol-key "<fn>")))
         (*diagnostic-role* :user)
         (*diagnostic-form* form)
         (*diagnostic-name*
           (if (or self *definition-name*)
               (qualified-name *current-namespace* (symbol-name name))
               (qualified-name (diagnostic-text (or *diagnostic-name* *current-namespace*) 128)
                               (anonymous-name "<fn>" form))))
         ;; Native workers and HIR frames share this symbol even without a site.
         (entry-name (make-symbol *diagnostic-name*))
         (*definition-name* nil)
         (environment (if self (bind-function-cell self environment) environment))
         (*bind-captured-call* (captured-call-binder environment))
         (signatures (function-signatures form args))
         (single (null (cdr signatures)))
         (single-name (and single (constant-hir entry-name)))
         (own-binder
           (when (and (or definition self initializer) (not callback) (not *debug-region*))
             (recursive-call-binder name (or self (eq initializer :lexical)) environment signatures)))
         (*bind-recursive-call*
           (or own-binder (and callback *bind-recursive-call* (lazy-recursive-binder *bind-recursive-call*))))
         (workers nil) (keys nil) (limit 0)
         (entries (loop for signature in signatures collect
                    (multiple-value-bind (entry worker receiver)
                        (lower-arity entry-name signature environment single-name callback)
                      (when own-binder (push (cons signature worker) workers))
                      (unless single
                        (let ((key (if (second signature) :variadic (first signature))))
                          (setf limit (max limit (first signature)))
                          (push (if receiver (list key) key) keys)))
                      entry)))
         (function (if single (car entries)
                       (apply #'named-hir 'dispatch-function
                              (constant-hir (list* entry-name limit (nreverse keys))) entries))))
    ;; Even a constant function with no Var references can be a method.
    (when *xref-hook* (funcall *xref-hook* :function entry-name))
    (when own-binder (funcall own-binder nil function workers))
    (when self (miricl-compiler::hir-write-variable self function environment))
    function))

(defun lower-initializer (form environment kind)
  ;; A display name alone does not establish that the immediately returned
  ;; value is this closure. Pass the marker only to the outermost expansion.
  (lower-expression form environment nil nil nil nil nil nil kind))

(defun lower-letfn (form args environment tail)
  (check-arity form args 1 nil)
  (let ((bindings (first args)) (names nil))
    (unless (and (eq (form-kind bindings) :vector) (evenp (length (form-value bindings))))
      (compile-error-at bindings "letfn* requires a vector of name/function pairs"))
    (loop for (name init) on (form-value bindings) by #'cddr for symbol = (binding-name name) do
      (when (member symbol names) (compile-error-at name "Duplicate letfn binding"))
      (unless (member (operator-name init) '("fn*" "fn" "clojure.core/fn") :test #'equal)
        (compile-error-at init "letfn* requires a function initializer"))
      (push symbol names)
      (setf environment (bind-function-cell symbol environment name)))
    (loop for (name init) on (form-value bindings) by #'cddr do
      (let ((*definition-name* (binding-name name)))
        (miricl-compiler::hir-write-variable *definition-name* (lower-initializer init environment :lexical)
                                            environment)))
    (lower-body (rest args) environment tail)))

(defun condition-binding (type condition)
  ;; A deferred constructor is paired with its written name. Preserve
  ;; ordinary Clojure catches even when a local has the same spelling.
  (cond ((symbolp type) (and (typep condition type) condition))
        ((exception-matches-p condition (if (consp type) (car type) type)) condition)
        ((and (consp type) (foreign-catch-p condition (cdr type))) (clj-error-cause condition))))

(defun invoke-condition-clauses (body &rest clauses)
  (let ((tag (gensym)) (value nil))
    (let ((exit (catch tag
                  (handler-bind
                      ((condition
                         (lambda (condition)
                           (loop for (type unwind handler) on clauses by #'cdddr
                                 for binding = (condition-binding type condition)
                                 when binding do
                                   (if unwind (throw tag (list handler condition (caught-calls condition) binding))
                                       (invoke-value-1 handler binding))))))
                    (setq value (funcall body))
                    nil))))
      (if exit
          (with-caught-throw (second exit) (third exit)
            (lambda () (funcall (first exit) (fourth exit))))
          value))))

(defun clj-restart-symbol (text)
  ;; Standard restart names interoperate with CL callers. Other names retain
  ;; their exact Clojure spelling, including any namespace and case.
  (or (find text '(abort continue muffle-warning store-value use-value)
            :test #'equal :key (lambda (name) (string-downcase (symbol-name name))))
      (symbol-key text)))

(defun restart-designator (value)
  (cond ((typep value 'restart) value)
        ((and (named-value-p value) (eq :keyword (named-value-kind value))
              (eql (named-value-separator value) (namespace-separator (named-value-text value))))
         (clj-restart-symbol (named-value-text value)))
        (t (raise-clj :argument "Expected a restart keyword or restart object"))))

(defun restart-condition (value)
  (when (and value (not (typep value 'condition))) (raise-clj :type "Expected a condition or nil"))
  value)

(defcore "find-restart" (1 2) (name &optional condition)
  (find-restart (restart-designator name) (restart-condition condition)))

(defcore "compute-restarts" (0 1) (&optional condition)
  (vector-value (compute-restarts (restart-condition condition))))

(defcore "restart-name" (1 1) (restart)
  (unless (typep restart 'restart) (raise-clj :type "Expected a restart object"))
  (let ((name (restart-name restart)))
    (when name
      (keyword-value (if (eq (symbol-package name) (find-package :miriclj.user))
                         (symbol-name name) (string-downcase (symbol-name name)))))))

(defcore "invoke-restart" (1 nil) (name &rest args)
  (let* ((identifier (restart-designator name))
         (restart (if (symbolp identifier) (find-restart identifier) identifier)))
    (unless restart (raise-clj :argument "No active restart named :~A" (named-value-text name)))
    (apply #'invoke-restart restart args)))

(defun restart-clause-function (callable)
  (lambda (&rest args) (apply #'invoke-value callable args)))

(defun lower-restart-clause (clause environment)
  (unless (and (eq (form-kind clause) :list) (cdr (form-value clause)))
    (compile-error-at clause "Expected a restart clause with a keyword and parameter vector"))
  (destructuring-bind (name params &rest body) (form-value clause)
    (unless (eq (form-kind name) :keyword)
      (compile-error-at name "Expected a restart keyword"))
    (unless (eq (form-kind params) :vector)
      (compile-error-at params "Expected a restart parameter vector"))
    (list (constant-hir (clj-restart-symbol (form-value name)))
          (named-hir 'restart-clause-function (lower-fn clause (cons params body) environment))
          (constant-hir nil))))

(defun condition-type-hir (type handler-p)
  (unless (or (eq (form-kind type) :symbol) (token-is type :keyword "default"))
    (compile-error-at type "Expected an exception type or :default"))
  (let ((name (form-value type)))
    (if (and handler-p (eql 0 (search "cl/" name)))
        (let ((symbol (find-symbol (string-upcase (subseq name 3)) :common-lisp)))
          (unless (and symbol (find-class symbol nil) (subtypep symbol 'condition))
            (compile-error-at type "Unknown Common Lisp condition type ~A" name))
          (constant-hir symbol))
        (constant-hir name))))

(defun lower-handler-bind (form args environment)
  (check-arity form args 1 nil)
  (let ((bindings (car args)) (*recurrence* nil))
    (unless (and (eq (form-kind bindings) :vector) (evenp (length (form-value bindings))))
      (compile-error-at bindings "handler-bind expects a vector of exception type and handler pairs"))
    (apply #'named-hir 'invoke-condition-clauses
           (miriclj.hir::closure nil nil (lambda () (lower-body (cdr args) environment nil)))
           (loop for (type handler) on (form-value bindings) by #'cddr
                 append (list (condition-type-hir type t) (constant-hir nil)
                              (lower-expression handler environment nil))))))

(defun lower-condition-clause (clause environment)
  (destructuring-bind (op type name &rest body) (form-value clause)
    (let* ((binding (binding-name name)) (catchp (equal (form-value op) "catch"))
           (spelling (form-value type))
           (foreign (and catchp (eq (form-kind type) :symbol)
                         (or (js-name-p spelling) (lexical-binding spelling environment)
                             (module-binding spelling)
                             (let ((var (find-var (resolve-qualified spelling))))
                               (and var (foreign-function-p (clj-var-root var))))))))
      (list (if foreign
                (named-hir 'cons (constant-hir spelling)
                  (miriclj.hir::closure nil nil (lambda () (lower-expression type environment nil))))
                (condition-type-hir type (not catchp)))
            (constant-hir catchp)
            (miriclj.hir::closure nil (list binding)
              (lambda ()
                (lower-body body (miriclj.hir::bind-value binding (miriclj.hir::argument 0) environment)
                            nil)))))))

(defun lower-with-restarts (body clauses environment)
  (if clauses
      (miriclj.hir::control 5
        (miriclj.hir::closure nil (list (gensym))
          (lambda ()
            ;; The runtime supplies this case's restart objects. Associate them
            ;; only across a directly protected signalling operation.
            (if (and body (null (cdr body)))
                (lower-expression (car body) environment nil nil (miriclj.hir::argument 0))
                (lower-body body environment nil))))
        nil (mapcan (lambda (clause) (lower-restart-clause clause environment)) clauses))
      (lower-body body environment nil)))

(defun lower-try (form args environment)
  (declare (ignore form))
  (let ((body nil) (handlers nil) (restarts nil) (cleanup nil) (*recurrence* nil))
    (dolist (item args)
      (let ((op (operator-name item)))
        (cond (cleanup (compile-error-at item "finally must be last"))
              ((member op '("catch" "handle" "restart") :test #'equal)
               (check-arity item (rest (form-value item)) 2 nil)
               (if (equal op "restart")
                   (push (derived-form item :list (cdr (form-value item))) restarts)
                   (push item handlers)))
              ((equal op "finally") (setq cleanup item))
              ((or handlers restarts) (compile-error-at item "Expected a try clause"))
              (t (push item body)))))
    (setq body (nreverse body) handlers (nreverse handlers) restarts (nreverse restarts))
    (labels ((with-restarts () (lower-with-restarts body restarts environment))
             (with-handlers ()
               (if handlers
                   (apply #'named-hir 'invoke-condition-clauses
                          (miriclj.hir::closure nil nil #'with-restarts)
                          (mapcan (lambda (clause) (lower-condition-clause clause environment)) handlers))
                   (with-restarts))))
      (if cleanup
          (miriclj.hir::control 3 (miriclj.hir::closure nil nil #'with-handlers)
            (miriclj.hir::closure nil nil (lambda () (lower-body (cdr (form-value cleanup)) environment nil))) nil)
          (with-handlers)))))

(defun refer-filters (options)
  ;; Parse the same values for REFER and literal :REFER-CLOJURE clauses.
  ;; Keep just names in the initializer. Resolve Vars on the receiving VM.
  (let ((only :all) (exclude nil) (rename nil) (seen nil))
    (loop for (option value) on options by #'cddr
          for key = (and (named-value-p option) (eq :keyword (named-value-kind option))
                         (named-value-text option)) do
      (unless (member key '("only" "exclude" "rename") :test #'equal)
        (raise-clj :argument "Expected :only, :exclude or :rename in refer"))
      (when (member key seen :test #'equal)
        (raise-clj :argument "Duplicate refer filter :~A" key))
      (push key seen)
      (cond ((equal key "rename")
             (unless (map-value-p value) (raise-clj :argument "Expected a symbol map for :rename"))
             (loop for s = (seq-value value) then (seq-next s) while s
                   for pair = (seq-first s) do
                     (push (cons (local-symbol-name (entry-part pair 0))
                                 (local-symbol-name (entry-part pair 1))) rename)))
            (t
             (unless (or (seq-value-p value) (and (equal key "exclude") (kindp value :set)))
               (raise-clj :argument "Expected a sequence of symbols for :~A" key))
             (let ((names (loop for s = (seq-value value) then (seq-next s) while s
                                collect (local-symbol-name (seq-first s)))))
               (if (equal key "only") (setf only names) (setf exclude names))))))
    (list only exclude rename)))

(defun refer-mappings (namespace owner filters &optional implicit)
  ;; A direct REFER adds mappings. An NS clause also controls the implicit
  ;; core fallback, so renamed and omitted names must stay hidden there.
  (destructuring-bind (only exclude rename) filters
    (let ((selected (make-hash-table :test 'equal)) (entries nil) (hidden nil))
      (labels ((offer (name)
                 (unless (member name exclude :test #'equal)
                   (let* ((local (or (cdr (assoc name rename :test #'equal)) name))
                          (key (qualified-name namespace local))
                          (target (qualified-name owner name))
                          (previous (gethash local selected))
                          (existing (or previous (and (find-var key) key)
                                        (gethash key *namespace-refers*))))
                     (when (and (stringp existing) (not (equal existing target)))
                       (raise-clj :state "Cannot refer ~A as ~A, already mapped to ~A" target local existing))
                     (unless previous
                       (setf (gethash local selected) target)
                       (push (cons local target) entries))))))
        (cond ((not (eq only :all))
               (mapc #'offer only)
               (when implicit
                 (map-namespace-vars owner nil
                   (lambda (name var)
                     (declare (ignore var))
                     (unless (gethash name selected) (push name hidden))))))
              (implicit
               (setf hidden (append exclude (mapcar #'car rename)))
               (dolist (pair rename) (offer (car pair))))
              (t
               (map-namespace-vars owner t
                 (lambda (name var) (declare (ignore var)) (offer name))))))
      (values entries hidden))))

(defun install-requires (namespace aliases refers modules runtime libraries &optional hidden)
  ;; Verify all requests before installing any mappings. FASL initializers
  ;; perform the same checks against the receiving instance's registry.
  (loop for (owner . filters) in libraries do
    (require-namespace owner)
    (when filters
      (setf refers (nconc (refer-mappings namespace owner filters) refers))))
  (loop with selected = (and refers (make-hash-table :test 'equal))
        for (local . qualified) in refers
        for owner = (and (stringp qualified) (subseq qualified 0 (position #\/ qualified)))
        when (and owner (not (assoc owner modules :test #'equal))) do
          (let ((var (find-var qualified)) (previous (gethash local selected)))
            (when (and previous (not (equal previous qualified)))
              (raise-clj :state "Conflicting referrals for ~A from ~A and ~A" local previous qualified))
            (setf (gethash local selected) qualified)
            (unless var (raise-clj :resolution "Cannot refer ~A, no such Var" qualified))
            (when (truthy-p (value-get (reference-state-meta (clj-var-state var)) (keyword-value "private")))
              (raise-clj :resolution "Cannot refer private Var ~A" qualified))))
  (when modules
    (check-module-requires modules refers runtime)
    (dolist (entry modules)
      (setf (gethash (car entry) *module-specifiers*) (cdr entry))))
  (dolist (pair aliases)
    (setf (gethash (qualified-name namespace (car pair)) *namespace-aliases*) (cdr pair)))
  (dolist (name hidden)
    (setf (gethash (qualified-name namespace name) *namespace-refers*) :unmapped))
  (dolist (pair refers)
    (setf (gethash (qualified-name namespace (car pair)) *namespace-refers*) (cdr pair)))
  nil)

(defcore "refer" (1 nil) (ns &rest filters)
  (let* ((owner (namespace-binding-name (namespace-object ns)))
         (entries (refer-mappings *current-namespace* owner (refer-filters filters))))
    (install-requires *current-namespace* nil entries nil t nil)))

(defun enter-namespace (namespace aliases refers meta modules &optional libraries core-filters)
  (multiple-value-bind (core hidden)
      (when core-filters (refer-mappings namespace "clojure.core" core-filters t))
    (install-requires namespace aliases (append core refers) modules nil libraries hidden))
  (let ((owner (installed-namespace namespace)))
    (when (equal namespace (first *loading-namespaces*))
      (setf (clj-namespace-load-state owner) :declared))
    (when meta (setf (reference-state-meta (clj-namespace-state owner)) meta))
    (let ((ns (gethash 'miriclj.user::|clojure.core/*ns*| *vars*)))
      ;; EVAL-SOURCE binds *ns* for a submission. Compiled file initializers
      ;; also run directly during library builds and loads, outside that scope.
      (when ns
        (if (assoc ns *var-bindings*) (set-bound-var ns owner)
            (bind-var-root ns owner nil)))))
  (setq *current-namespace* namespace)
  nil)

(defun parse-requires (specs &optional multi-host-specs)
  ;; Parsing is also used by syntax-only module discovery. Keep all I/O
  ;; and namespace lookups in the executable initializer. Keep USE and
  ;; REQUIRE specs in source order so their initializers run in order.
  (let ((aliases nil) (refers nil) (modules nil) (libraries nil) (multi-host-aliases nil))
    (loop for (use-p . spec) in specs do
      (let ((parts (case (form-kind spec)
                     ((:symbol :literal) (list spec))
                     (:vector (form-value spec)))))
        (unless (and (consp parts) (or (eq (form-kind (car parts)) :symbol)
                                       (and (eq (form-kind (car parts)) :literal)
                                            (stringp (form-value (car parts)))
                                            (plusp (length (form-value (car parts))))))
                     (evenp (length (cdr parts))))
          (compile-error-at spec "Malformed namespace require"))
        (let* ((name (form-value (car parts))) (seen nil) (filters nil)
               (module (eq (form-kind (car parts)) :literal))
               (owner (if module (module-owner name) name)))
          (when (and use-p module) (compile-error-at spec "Expected a Clojure namespace for use"))
          (if module (pushnew (cons owner name) modules :test #'equal)
              (push (cons owner nil) libraries))
          (flet ((refer (item &optional key)
                   (unless (and (eq (form-kind item) :symbol)
                                (plusp (length (form-value item)))
                                (not (namespace-separator (form-value item))))
                     (compile-error-at item "Expected an unqualified referred name"))
                   (push (cons (form-value item) (qualified-name owner (or key (form-value item)))) refers)))
            (loop for (option operand) on (cdr parts) by #'cddr do
              (when (and (or module use-p) (eq :keyword (form-kind option)))
                (when (member (form-value option) seen :test #'equal)
                  (compile-error-at option "Duplicate ~A option :~A"
                                    (if module "JavaScript require" "use") (form-value option)))
                (push (form-value option) seen))
              (cond ((and (token-is option :keyword "as") (eq (form-kind operand) :symbol))
                     (when (or (zerop (length (form-value operand))) (find #\/ (form-value operand))
                               (and module (token-is operand :symbol "js")))
                       (compile-error-at operand "Expected an unqualified alias other than js for a module"))
                     (let ((alias (form-value operand)))
                       ;; Each enabled backend enters the same namespace. A
                       ;; repeated alias would silently redirect another arm.
                       (when multi-host-specs
                         (let ((multi (member spec multi-host-specs)))
                           (when (if multi (assoc alias aliases :test #'equal)
                                     (member alias multi-host-aliases :test #'equal))
                             (compile-error-at operand "Duplicate alias ~A in multi-host :require. Use distinct aliases"
                                               alias))
                           (when multi (push alias multi-host-aliases))))
                       (push (cons alias owner) aliases)))
                    (use-p
                     (push (quoted-value option) filters)
                     (push (quoted-value operand) filters))
                    ((and (token-is option :keyword "refer")
                          (or (eq (form-kind operand) :vector) (and (not module) (eq (form-kind operand) :list))))
                     (mapc #'refer (form-value operand)))
                    ((and (not module) (token-is option :keyword "refer") (token-is operand :keyword "all"))
                     (setf (cdar libraries) '(:all nil nil)))
                    ((and module (token-is option :keyword "default")) (refer operand "default"))
                    (t (compile-error-at option "Unsupported :require option"))))
            (when use-p (setf (cdar libraries) (refer-filters (nreverse filters))))))))
    (values aliases refers (nreverse modules) (nreverse libraries))))

(defun request-libraries (specs use-p)
  ;; Runtime requests receive values, usually quoted libspecs.
  (let ((origin (make-form :file (if use-p "<use>" "<require>") :line 1 :column 1)))
    (multiple-value-bind (aliases refers modules libraries)
        (parse-requires (loop for spec in specs collect (cons use-p (value-form spec origin))))
      (install-requires *current-namespace* aliases refers modules t libraries))))

(defcore "require" (1 nil) (&rest specs) (request-libraries specs nil))
(defcore "use" (1 nil) (&rest specs) (request-libraries specs t))

(defun target-case-forms (form)
  ;; Libspecs are data, so ordinary macroexpansion cannot select them.
  ;; Keep exactly the same forms during compilation and syntax-only scans.
  (multiple-value-bind (arms multiple) (selected-target-clauses (rest (form-value form)) t)
    (values (mapcar #'cdr arms) multiple)))

(defun parse-namespace (form args)
  (check-arity form args 1 nil)
  (let* ((namespace (pop args)) (meta (form-meta namespace)))
    (unless (eq (form-kind namespace) :symbol) (compile-error-at namespace "Expected namespace name"))
    (when (docstring-form-p (first args))
      (setf meta (assoc-pair meta (keyword-value "doc") (form-value (pop args)))))
    (when (and args (eq :map (form-kind (first args))))
      (setf meta (conj-one (or meta (%collection :map #())) (quoted-value (pop args)))))
    (region-option namespace meta "miriclj/debug" nil)
    (region-option namespace meta "miriclj/native-disassembly" nil)
    (region-option namespace meta "miriclj/direct-linking" nil)
    (let ((filters nil) (multi-host-specs nil))
      (multiple-value-bind (aliases refers modules libraries)
          (parse-requires
            (loop for clause in args for parts = (and (eq (form-kind clause) :list) (form-value clause))
                  for use-p = (token-is (first parts) :keyword "use")
                  append (cond ((or use-p (token-is (first parts) :keyword "require"))
                                (loop for spec in (rest parts)
                                      if (equal (operator-name spec) "miriclj/target-case")
                                        append (multiple-value-bind (items multiple) (target-case-forms spec)
                                                 (when multiple (setf multi-host-specs (append items multi-host-specs)))
                                                 (loop for item in items
                                                       unless (and (eq (form-kind item) :literal)
                                                                   (null (form-value item)))
                                                         collect (cons use-p item)))
                                      else collect (cons use-p spec)))
                               ((token-is (first parts) :keyword "refer-clojure")
                                (setf filters (append (rest parts) filters)) nil)
                               (t (compile-error-at clause "Expected :require, :use or :refer-clojure clause"))))
            multi-host-specs)
        (values (form-value namespace) aliases refers meta modules libraries
                (when filters (refer-filters (mapcar #'quoted-value filters))))))))

(defun lower-ns (form args)
  (multiple-value-bind (namespace aliases refers meta modules libraries filters) (parse-namespace form args)
    (named-hir 'enter-namespace (constant-hir namespace)
               (constant-hir aliases) (constant-hir refers) (constant-hir meta) (constant-hir modules)
               (constant-hir libraries) (constant-hir filters))))

(defun function-declaration (form name body)
  (let* ((meta (form-meta name))
         (doc (when (docstring-form-p (first body)) (form-value (pop body)))))
    (when doc (setf meta (assoc-pair meta (keyword-value "doc") doc)))
    (when (and body (eq (form-kind (first body)) :map))
      (setf meta (conj-one (or meta (%collection :map #())) (quoted-value (pop body)))))
    (when (and body (eq :list (form-kind (first body))) (eq :map (form-kind (car (last body)))))
      (setf meta (conj-one (or meta (%collection :map #())) (quoted-value (car (last body))))
            body (butlast body)))
    (unless body (compile-error-at form "Missing function signature"))
    (let ((params (if (eq :vector (form-kind (first body))) (list (first body))
                      (loop for clause in body collect
                        (if (and (eq (form-kind clause) :list) (form-value clause))
                            (first (form-value clause)) (compile-error-at clause "Invalid function signature"))))))
      (values body (assoc-pair meta (keyword-value "arglists")
                               (make-data :list (mapcar #'quoted-value params)))))))

(defun definition-source-form ()
  ;; A definition has one written anchor even when each of several
  ;; arities has its own worker. Only the active reader can supply it.
  (let* ((form (written-form)) (reader *diagnostic-reader*))
    (when (and reader form (plusp (source-debug-level))
               (eq (source-reader-stamp reader) (form-stamp form))
               (form-start form) (form-end form)
               (<= (length (source-reader-file reader)) 1024))
      form)))

(defun definition-source-metadata (meta)
  (let ((form (definition-source-form)) (reader *diagnostic-reader*))
    (when form
      (setf meta (value-assoc meta
                   (keyword-value "file") (source-reader-file reader)
                   (keyword-value "line") (form-line form)
                   (keyword-value "column") (form-column form)
                   (keyword-value "miriclj/start") (form-start form)
                   (keyword-value "miriclj/end") (form-end form)))
      ;; An absolute editor filename names the client filesystem. Nested
      ;; requires have their own readers and still name guest files.
      (when (source-reader-editor-file-p reader)
        (setf meta (assoc-pair meta (keyword-value "miriclj/editor-file") t)))
      (when (source-reader-revision reader)
        (setf meta (assoc-pair meta (keyword-value "miriclj/revision")
                               (source-reader-revision reader)))))
    meta))

(defun lower-definition-metadata (form meta environment functionp)
  ;; DEF evaluates metadata expressions in the defining lexical environment.
  ;; DEFN and DEFMACRO supply their parameter lists as quoted data.
  (let ((arglists (keyword-value "arglists"))
        (meta (definition-source-metadata meta)))
    (flet ((expression-p (value)
             (or (collection-p value) (binding-symbol-p value) (js-literal-code-p value))))
      (if (loop for entry in (data-items meta)
                for key = (entry-part entry 0)
                thereis (or (expression-p key)
                            (and (not (and functionp (value-equal key arglists)))
                                 (expression-p (entry-part entry 1)))))
          (lower-expression
           (value-form (if functionp
                           (assoc-pair meta arglists (binding-call "quote" (value-get meta arglists)))
                           meta)
                       form)
           environment nil)
          (constant-hir meta)))))

(defun lower-def (form args environment functionp)
  (check-arity form args (if functionp 2 1) (unless functionp 3))
  (let* ((name (first args)) (symbol (binding-name name))
         (qualified (qualified-name *current-namespace* (form-value name)))
         (*definition-name* symbol) (meta (form-meta name)))
    (predeclare-var qualified)
    (when (and (not functionp) (= 3 (length args)))
      (unless (and (eq (form-kind (second args)) :literal) (stringp (form-value (second args))))
        (compile-error-at (second args) "Expected a def docstring"))
      (setf meta (assoc-pair meta (keyword-value "doc") (form-value (second args)))
            args (list name (third args))))
    (multiple-value-bind (body attributes)
        (if functionp (function-declaration form name (rest args)) (values (rest args) meta))
      (let ((*debug-region* (region-option name attributes "miriclj/debug" *debug-region*))
            (*native-disassembly* (region-option name attributes "miriclj/native-disassembly" *native-disassembly*)))
        (at-expression form form environment
          (lambda ()
            (let ((var (constant-hir qualified))
                  (meta (lower-definition-metadata form attributes environment functionp)))
              (if body
                  (let ((value (if functionp (lower-fn form body environment nil name)
                                   (lower-initializer (first body) environment :var))))
                    (cond ((and functionp *building-core-library* (equal *current-namespace* "clojure.core"))
                           (named-hir 'install-core-function var meta value))
                          ((and *library-direct-links* (= *expansion-depth* 1))
                           (named-hir 'install-library-function var meta value (constant-hir (make-symbol qualified))))
                          (t (named-hir 'define-var var meta value))))
                  (named-hir 'define-var var meta)))))))))

(defun direct-linking-option (form)
  (let* ((var (gethash 'miriclj.user::|clojure.core/*compiler-options*| *vars*))
         (options (when var (var-value var))))
    (when options
      (multiple-value-bind (value present) (value-lookup options (keyword-value "direct-linking"))
        (when present (return-from direct-linking-option (truthy-p value)))))
    (namespace-option form "miriclj/direct-linking"
                      (if (eq *default-direct-linking* :core)
                          (equal *current-namespace* "clojure.core")
                          *default-direct-linking*))))

(defun inline-core-call-p (spec arity form)
  ;; A fixed expander with no :inline-arities predicate sees every call,
  ;; including invalid arities. Filtered calls outside the set stay live.
  (case spec
    (:one-or-more (plusp arity))
    (:two-or-more (>= arity 2))
    (otherwise
     (if (integerp spec)
         (or (= spec arity) (syntax-error-at :arity form "~A expects ~D argument~:P, got ~D"
                                              (form-value form) spec arity))
         (member arity spec)))))

(defun matching-rest-worker (callable arity prefix)
  ;; A hint predicts the split only. The captured function supplies the
  ;; actual wrapped entry, and an exact fixed arity always takes priority.
  (and (clj-function-p callable) (eql prefix (clj-function-limit callable))
       (<= prefix arity) (not (assoc arity (clj-function-fixed callable)))
       (clj-function-variadic callable)))

(defun named-call-target (operator environment arity &optional form)
  ;; Values and quoted Vars still follow the live registry. Only a resolved
  ;; operator in function position is eligible for linking.
  (when (and operator (not (lexical-binding operator environment)))
    (let* ((qualified (resolve-qualified operator))
           (key (gethash qualified *vars*))
           (var (and key (gethash key *vars*)))
           (core (and key (boundp key) key))
           (root (and var (clj-var-root var)))
           (link (or (and var *library-direct-links* (gethash var *library-direct-links*)) core))
           (entry (and link (symbol-value link)))
           (same (and entry (eq root (if (simple-vector-p entry) (svref entry 0) entry))))
           (meta (and var (reference-state-meta (clj-var-state var))))
           (plan (gethash qualified *core-call-workers*))
           (rest (and form *bind-loop-call* (not *debug-region*) (not *expand-hook*)
                      (not (form-meta form)) (clj-function-p root)
                      (let ((prefix (clj-function-limit root)))
                        (and (matching-rest-worker root arity prefix) prefix)))))
      (when (and form core var (eq core link) (functionp entry)
                 (not (clj-var-macro-p var)) (not (clj-var-dynamic-p var))
                 (not (member qualified *pending-names* :test #'equal))
                 (inline-core-call-p (clj-var-inline-arities var) arity form))
        (return-from named-call-target
          (values core nil t (and (eq entry (car plan)) (core-call-worker plan arity)) core :inline)))
      (if (and *direct-linking* var
               (or same (not (or *building-core-library* *library-direct-links*)))
               (not (member qualified *pending-names* :test #'equal))
               (not (clj-var-macro-p var)) (not (clj-var-dynamic-p var))
               (not (assoc var *var-bindings*))
               (not (and meta (truthy-p (value-lookup meta (keyword-value "redef")))))
               (or (functionp root) (clj-function-p root)))
          (let* ((fixed (and (clj-function-p root) (assoc arity (clj-function-fixed root))))
                 (index (cond ((and same (clj-function-p root)) (if fixed (1+ arity) 0))
                              (fixed 1)))
                 (canonical (and same (eq link core)))
                 (slot (if same link
                           ;; This interactive call owns its snapshot. A portable
                           ;; library instead refers to its definition initializer.
                           (let ((slot (make-symbol qualified)))
                             (set slot (if fixed (vector root (cdr fixed)) root))
                             slot))))
            (values slot index (or (functionp root) fixed)
                    (and canonical (eq root (car plan)) (core-call-worker plan arity))
                    (and canonical (functionp root) core) nil rest))
          (values nil nil nil
                  (and (second plan) core (eq (symbol-value core) (car plan))
                       (core-call-worker plan arity))
                  core nil rest)))))

(defun original-core-function-p (callable key)
  ;; A primitive link holds its registering callable. Clojure definitions
  ;; have entry vectors. Before core initialization use the primitive registry.
  (and callable
       (let ((entry (and (boundp key) (symbol-value key))))
         (eq callable (if (functionp entry) entry
                          (core-function (subseq (symbol-name key) (length "clojure.core/"))))))))

(defun invoke-protected-signaller (callable condition restarts)
  ;; A local binding or a redefined Var still receives the ordinary call.
  (cond ((original-core-function-p callable 'miriclj.user::|clojure.core/signal|)
         (signal-condition-value condition nil restarts))
        ((original-core-function-p callable 'miriclj.user::|clojure.core/error|)
         (signal-condition-value condition t restarts))
        (t (invoke-value-1 callable condition))))

(defun lower-named-operator (form environment slot index &optional unused)
  (if slot
      (let ((entries nil)
            (*debug-region* (region-option form (form-meta form) "miriclj/debug" *debug-region*))
            (*native-disassembly* (region-option form (form-meta form) "miriclj/native-disassembly"
                                                 *native-disassembly*)))
        (known-var-key form)
        (let ((operator
                (at-expression form form environment
                  (lambda ()
                    (unless (and unused (not *debug-region*))
                      (setf entries (miriclj.hir::hir-read-variable slot nil))
                      ;; A debugger observing the operator sees the Clojure
                      ;; function, including when a fixed worker handles the call.
                      (if (and index (or *debug-region* (zerop index)))
                          (named-hir 'svref entries (constant-hir 0)) entries))))))
          (if (and index (plusp index)) (named-hir 'svref entries (constant-hir index)) operator)))
      (lower-expression form environment nil)))

(defun lower-boolean (test)
  (miriclj.hir::conditional test
    (lambda () (constant-hir t)) (lambda () (constant-hir :false))))

(defun lower-integer-guard (arguments fast fallback)
  ;; The fixed workers below accept one or two already evaluated operands.
  ;; HIR-PRIMARY-CONSTANT follows bounded forwarding and returns NIL for
  ;; unknowns. Keep every guard in the compiler-free frontend and at steps.
  (when (and (not *debug-region*) (fboundp 'miricl-compiler::hir-primary-constant))
    (setq arguments
          (remove-if (lambda (value) (integerp (miricl-compiler::hir-primary-constant value)))
                     arguments)))
  (if arguments
      (let ((first (named-hir 'integerp (first arguments))))
        (miriclj.hir::conditional
         (if (cdr arguments)
             (miriclj.hir::conditional first
               (lambda () (named-hir 'integerp (second arguments)))
               (lambda () (constant-hir nil)))
             first)
         fast fallback))
      (funcall fast)))

(defun lower-inline-worker (worker arguments fallback as-test)
  ;; Operands are already HIR values. Only plain integers can use CL
  ;; arithmetic directly. Other numeric representations need the worker's
  ;; coercion, promotion and error rules.
  (let* ((op (case worker
               (clj-increment '1+) (clj-decrement '1-) (clj-add '+)
               ((clj-subtract clj-negate) '-) (clj-multiply '*)
               (clj-zero 'zerop) (clj-positive 'plusp) (clj-negative 'minusp)
               (clj-less '<) (clj-greater '>) (clj-less-equal '<=)
               (clj-greater-equal '>=) ((clj-number-equal clj-equal) '=)))
         (predicate (member op '(zerop plusp minusp < > <= >= =)))
         (emit-boolean (or as-test #'lower-boolean)))
    (if op
        (lower-integer-guard arguments
          (lambda ()
            (let ((result (miriclj.hir::call-named op arguments)))
              (if predicate
                  (funcall emit-boolean result)
                  (miriclj.hir::conditional
                   (named-hir 'typep result (constant-hir '(signed-byte 64)))
                   (lambda () result) (lambda () (named-hir 'make-bigint result))))))
          ;; These fixed comparison workers use CLJ-BOOL even for the
          ;; non-integer cases. Match the fast arm's CL truth convention.
          (if (and predicate as-test)
              (lambda () (named-hir 'eq (funcall fallback) (constant-hir t)))
              fallback))
        (case worker
          (clj-identical
           (funcall emit-boolean (reference-eq (first arguments) (second arguments) :hir t)))
          (clj-nil-test
           (miriclj.hir::conditional (first arguments)
             (lambda () (funcall emit-boolean (named-hir 'eq (first arguments) (constant-hir :js-undefined))))
             (lambda () (constant-hir t))))
          (clj-reduced-test
           (if as-test (funcall as-test (named-hir 'clj-reduced-p (first arguments)))
               (funcall fallback)))
          (clj-boolean (funcall emit-boolean (lower-test (first arguments))))
          (otherwise (funcall fallback))))))

(defun lower-loop-call (callable arguments ordinary &optional rest)
  (let* ((owner (gensym)) (worker (gensym))
         (locals (funcall *bind-loop-call* owner worker)))
    (unless locals (return-from lower-loop-call (funcall ordinary)))
    ;; Resolve the first captured callable just as for a reduction step.
    ;; Cache its positional entry only for that identity. A failed selection
    ;; disables the site without retaining a collection or an unhandled callable.
    (flet ((initialize ()
             (let* ((arity (constant-hir (length arguments)))
                    (entry (if rest (named-hir 'matching-rest-worker callable arity (constant-hir rest))
                               (named-hir 'positional-worker callable arity))))
               (miricl-compiler::hir-write-variable owner
                 (miriclj.hir::conditional entry (lambda () callable) (lambda () (constant-hir t))) locals)
               (miricl-compiler::hir-write-variable worker entry locals))))
      (let* ((previous (miriclj.hir::hir-read-variable owner locals))
             (selected
               (miriclj.hir::conditional (named-hir 'eq callable previous)
                 (lambda () (miriclj.hir::hir-read-variable worker locals))
                 (lambda ()
                   (miriclj.hir::conditional previous (lambda () (constant-hir nil)) #'initialize)))))
        (miriclj.hir::conditional selected
          (lambda () (invoke-positional-worker selected rest arguments)) ordinary)))))

(defun lower-invocation (items op environment as-test &optional awaited lazy-link)
  ;; A plain lexical operator cannot expand. Its private worker observes
  ;; the original argument list and preserves live Vars and error timing.
  (when (and (not awaited) *bind-captured-call* op (not *debug-region*) (not (form-meta (car items)))
             (< *expansion-depth* 128))
    (let* ((selector (case (length (cdr items))
                       (1 'unary-callable) (2 'binary-callable) (3 'ternary-callable)))
           (binding (and selector (lexical-binding op environment)))
           (worker (and binding (not (mutable-field-place (car items) environment))
                        (funcall *bind-captured-call* binding selector))))
      (when worker
        (return-from lower-invocation (miriclj.hir::invoke worker (exprs (cdr items) environment))))))
  (multiple-value-bind (slot index direct worker core inline rest)
      (named-call-target op environment (length (cdr items)) (car items))
    ;; Capture the function before evaluating operands, each exactly once.
    (let* ((recursive
             (and *bind-recursive-call* op (not awaited) (not *debug-region*)
                  (not slot) (not worker) (not *bind-loop-call*) (not (form-meta (car items)))
                  (< *expansion-depth* 128) (not (mutable-field-place (car items) environment))
                  (funcall *bind-recursive-call* op environment (length (cdr items)))))
           ;; A lexical self binding cannot be reassigned. The ordinary
           ;; owner is still available when a function escapes as a value.
           (callable (unless (and recursive (lexical-binding op environment))
                       (lower-named-operator (car items) environment slot index worker)))
           ;; Offer the enclosing operation only to the immediately expanded
           ;; operand. A miss already lowered that operand, including macros.
           (private (and (not awaited) (not (form-meta (car items)))
                         (not *debug-region*) (not *native-disassembly*) (not *expand-hook*)
                         (< miriclj.hir::*ordinary-debug-level* 2)))
           (combined nil)
           (arguments
             (cond
               ((and private (equal op "miriclj.internal/lazy-sequence") (not worker) (not index)
                     (cdr items) (null (cddr items)))
                (list (lower-expression (second items) environment nil nil nil nil
                        (lambda (name thunk receiver)
                          (setf combined
                                (if (and lazy-link (not receiver))
                                    (funcall lazy-link callable name thunk)
                                    (named-hir 'private-lazy-sequence callable name thunk
                                               (constant-hir receiver))))))))
               ((and private slot (eq worker 'cons-value))
                (let* ((head (lower-expression (second items) environment nil))
                       (tail (lower-expression (third items) environment nil nil nil nil nil nil nil
                               (lambda (constructor name thunk)
                                 (setf combined (named-hir 'private-lazy-link head constructor name thunk))))))
                  (list head tail)))
               (t (exprs (cdr items) environment))))
           (invoker (nth (length arguments)
                         '(invoke-value-0 invoke-value-1 invoke-value-2
                           invoke-value-3 invoke-value-4 invoke-value-5
                           invoke-value-6 invoke-value-7 invoke-value-8))))
      (flet ((ordinary ()
               (apply #'named-hir (if awaited 'invoke-for-await (or invoker 'invoke-value)) callable arguments))
             (positional ()
               (cond ((or (integerp worker) (eq worker t)) (constant-hir worker))
                     ((eq worker 'core-list) (emit-data :list arguments))
                     ((eq worker 'core-vector) (emit-data :vector arguments))
                     (t (miriclj.hir::call-named worker arguments)))))
        (cond (combined)
              ((and inline worker) (lower-inline-worker worker arguments #'positional as-test))
              ;; Both a live Var and a direct link deliver the public
              ;; function here. Keep wide calls on the same guarded path.
              ((and rest (not awaited) (not direct) (not worker))
               (lower-loop-call callable arguments #'ordinary rest))
              (slot (cond (worker (positional))
                          (direct (miriclj.hir::invoke callable arguments))
                          (t (ordinary))))
              (worker
               ;; The core initializer supplies the primitive slot. Read it
               ;; after the operands, comparing with the captured operator.
               (miriclj.hir::conditional
                (named-hir 'eq callable (miriclj.hir::hir-read-variable core nil))
                #'positional #'ordinary))
              ;; Check the emitted operator after expansion. A keyword or
              ;; quoted symbol invokes ILookup with the receiver first, even
              ;; when GET is rebound. Keep an explicit NIL default distinct.
              ((and (not op) (member invoker '(invoke-value-1 invoke-value-2))
                    (fboundp 'miricl-compiler::hir-primary-constant)
                    (named-value-p (miricl-compiler::hir-primary-constant callable)))
               (if (cdr arguments)
                   (named-hir 'lookup-three (first arguments) callable (second arguments))
                   (named-hir 'lookup-two (first arguments) callable)))
              ((and (not awaited) invoker *bind-loop-call* (not *debug-region*))
               (lower-loop-call callable arguments #'ordinary))
              (recursive (funcall recursive callable arguments #'ordinary))
              (t (ordinary)))))))

(defun checked-walk-target (form args)
  ;; The worker slots cover consecutive local counts, starting at the
  ;; first non-NIL slot. The marker and fallback are two more operands.
  (let* ((marker (first args))
         (row (and marker (eq (form-kind marker) :symbol)
                   (assoc (form-value marker)
                          '(("repeat" repeated-sequence finite-repeated-sequence)
                            ("iterate" nil iterated-sequence)
                            ("repeatedly" generated-sequence)
                            ("take" nil taken-sequence)
                            ("map-indexed" nil indexed-map-sequence)
                            ("take-while" nil take-while-sequence)
                            ("reductions" nil nil reductions-sequence)
                            ("cycle" cycling-sequence)) :test #'equal))))
    (if row
        (check-arity form args (+ 2 (position-if #'identity row :start 1)) (1+ (length row)))
        ;; Unrecognized hints retain the ordinary fallback syntax.
        (check-arity form args 3 4))
    (when row (nth (- (length args) 2) row))))

(defun lower-lazy-walk (target marker args environment)
  ;; Only the packaged definition opts in. Keep its unresolved self key
  ;; and exactly the linked, non-dynamic constructor Var its source reads.
  (let* ((name (form-value marker))
         (ctor "miriclj.internal/lazy-sequence")
         (var (find-var ctor))
         (key (resolve-qualified name)))
    (labels ((lazy-form (node)
               (when (and (consp (form-value node)) (not (eq (form-kind node) :literal)))
                 (if (equal (operator-name node) "lazy-seq") node
                     (some #'lazy-form (form-value node))))))
      (let ((lazy (lazy-form (car (last args)))))
        (when (and lazy var (eq *vars* *primary-vars*) *bind-recursive-call*
                   (not *async-function*) (not *native-disassembly*) (< (source-debug-level) 2)
                   (not *xref-hook*) (not *debug-expression-hook*)
                   (not (form-meta marker))
                   (equal key (qualified-name "clojure.core" name))
                   (member key *pending-names* :test #'equal)
                   (not (language-macro-var name))
                   (equal (resolve-qualified ctor) ctor) (not (member ctor *pending-names* :test #'equal))
                   (not (clj-var-dynamic-p var)) (not (clj-var-macro-p var))
                   (not (named-call-target ctor environment 1)))
          (let* ((local (member target '(cycling-sequence indexed-map-sequence)))
                 (owner (unless local (funcall *bind-recursive-call* name environment :owner))))
            (when (or local owner)
              (let* ((label (qualified-name (if local "clojure.core/walk" *diagnostic-name*)
                                            (anonymous-name "<fn>" lazy)))
                     (context (named-hir 'cons (constant-hir var) (constant-hir (make-symbol label)))))
                (apply #'named-hir target context
                       (append (unless local (list owner (constant-hir (symbol-key key))))
                               (exprs (butlast args) environment)))))))))))

(defun lower-reduce-suffix (args environment)
  ;; The binder identifies the owner and arity. Only packaged core.clj
  ;; guarantees that the seeded entry is just REDUCE-STORAGE-OR.
  ;; The nonempty branch has already called SEQ. Read its
  ;; pending operator once before FIRST, including on the fallback path.
  (let* ((body (third args)) (name (operator-name body)) (parts (form-value body)))
    (flet ((projection-p (form op)
             (and (equal (operator-name form) op) (= (length (form-value form)) 2)
                  (token-is (second (form-value form)) :symbol (form-value (second args))))))
      (unless (and *building-core-library* (equal *current-namespace* "clojure.core")
                   (eq *vars* *primary-vars*) *bind-recursive-call* (not *bind-loop-call*)
                   (not *async-function*) (not *native-disassembly*) (< (source-debug-level) 2)
                   (not *xref-hook*) (not *debug-expression-hook*)
                   (equal name "reduce") (not (language-macro-var name))
                   (member "clojure.core/reduce" *pending-names* :test #'equal)
                   (= (length parts) 4) (token-is (second parts) :symbol (form-value (first args)))
                   (projection-p (third parts) "first") (projection-p (fourth parts) "rest"))
        (return-from lower-reduce-suffix nil)))
    (let* ((owner (funcall *bind-recursive-call* name environment :owner))
           (recur (and owner (funcall *bind-recursive-call* name environment 3))))
      (when recur
        (let* ((op (lower-expression (first parts) environment nil))
               (f (lower-expression (second parts) environment nil))
               (seed (lower-expression (third parts) environment nil))
               (s (lower-expression (second args) environment nil))
               (suffix (named-hir 'suffix-reducer op owner s)))
          (miriclj.hir::conditional suffix
            (lambda () (named-hir 'reduce-storage f seed s suffix))
            (lambda ()
              (let ((tail (lower-expression (fourth parts) environment nil)))
                (funcall recur op (list f seed tail)
                  (lambda () (named-hir 'invoke-value-3 op f seed tail)))))))))))

(defun lower-storage-call (form args environment tail operation)
  (let* ((target (ecase operation
                   (:walk (checked-walk-target form args))
                   (:reduce (check-arity form args 3 4))
                   (:last (check-arity form args 2))
                   (:map (check-arity form args 3))))
         (marker (when (eq operation :walk) (pop args)))
         (operation (if (and (eq operation :reduce) (null (fourth args))) :suffix operation))
         (coll (car (last args 2))) (fallback (car (last args))))
    (flet ((original-call-p (name)
             (multiple-value-bind (slot index direct worker canonical)
                 (named-call-target name environment (if (equal name "cons") 2 1))
               (declare (ignore index direct worker))
               (and slot (eq slot canonical)
                    (eq slot (existing-symbol-key (qualified-name "clojure.core" name)))
                    (eq (symbol-value slot) (core-function name)))))
           (bootstrap-macro-p (name expansion)
             (let ((var (language-macro-var name)))
               (and var (not (lexical-binding name environment))
                    (equal expansion (clj-var-macro-p var))))))
      (labels ((annotated-p (node)
                 (or (form-meta node)
                     (and (consp (form-value node)) (not (eq (form-kind node) :literal))
                          (some #'annotated-p (form-value node)))))
               (source-body () (lower-expression fallback environment tail)))
        ;; Both paths use the same already evaluated lexical arguments.
        ;; Keep the source body and its sites when its calls can change.
        (dolist (operand (butlast args))
          (unless (and (eq (form-kind operand) :symbol)
                       (lexical-binding (form-value operand) environment))
            (compile-error-at operand "Storage operation requires a local binding")))
        (if (and *direct-linking* (not *debug-region*) (not *expand-hook*)
                 (not (some #'annotated-p args))
                 (bootstrap-macro-p "let" "let*")
                 (ecase operation
                   (:last (and (< (source-debug-level) 2) (bootstrap-macro-p "loop" "loop*")
                               (every #'original-call-p '("first" "next"))))
                   ;; The packaged source owns the lazy-seq and when-let
                   ;; macros. Interactive redefinitions retain their body.
                   (:map (and *building-core-library* (equal *current-namespace* "clojure.core")
                              (bootstrap-macro-p "fn" "fn*")
                              (every #'original-call-p '("seq" "first" "rest" "cons"))))
                   (:walk (and target *building-core-library* (equal *current-namespace* "clojure.core")
                               (bootstrap-macro-p "fn" "fn*")
                               (every #'original-call-p '("seq" "first" "rest" "cons"))
                               (case target
                                 (reductions-sequence (every #'original-call-p '("reduced?" "list" "deref")))
                                 (indexed-map-sequence (original-call-p "inc"))
                                 (take-while-sequence t)
                                 (otherwise (every #'original-call-p '("next" "pos?" "dec" "long"))))))
                   ((:reduce :suffix)
                    (and (bootstrap-macro-p "loop" "loop*")
                         (every #'original-call-p '("seq" "first" "reduced?" "deref" "next"))
                         (or (eq operation :reduce)
                             (and (not (form-meta form)) (not (form-meta (car (form-value form))))
                                  (original-call-p "rest")))))))
            (case operation
              (:walk (or (lower-lazy-walk target marker args environment) (source-body)))
              (:suffix (or (lower-reduce-suffix args environment) (source-body)))
              (:map (named-hir 'mapped-sequence (lower-expression (first args) environment nil)
                               (lower-expression coll environment nil)))
              (otherwise
                (let* ((receiver (lower-expression coll environment nil))
                       (lastp (eq operation :last))
                       (storage (named-hir (if lastp 'last-storage 'reducible-storage) receiver)))
                  (miriclj.hir::conditional storage
                    (lambda ()
                      (if lastp (named-hir 'last-storage-item storage)
                          (named-hir 'reduce-storage (lower-expression (first args) environment nil)
                                     (lower-expression (second args) environment nil) receiver storage)))
                    #'source-body))))
            (source-body))))))

(defun lower-test (value)
  ;; A HIR branch already treats NIL as false. Normalize the other two
  ;; false values here so ordinary conditions need no runtime call.
  (miriclj.hir::conditional (named-hir 'eq value (constant-hir :false))
    (lambda () (constant-hir nil))
    (lambda ()
      (miriclj.hir::conditional (named-hir 'eq value (constant-hir :js-undefined))
        (lambda () (constant-hir nil)) (lambda () value)))))

(defun lower-if-test (form environment)
  ;; Only the resolved, immediately tested inline predicate may consume
  ;; this demand. Operands, live calls and debug steps keep Clojure values.
  (let* ((normalized nil)
         (value (lower-expression form environment nil nil nil
                  (lambda (test) (setq normalized t) test))))
    (if normalized value (lower-test value))))

(defun lower-call (form environment tail &optional restarts as-test awaited lazy-link)
  (let* ((items (form-value form)) (args (cdr items)) (op (operator-name form)))
    (cond
      ((null items) (emit-data :list nil))
      ((and *async-function* (equal op "await") (not (lexical-binding op environment))
            (equal (resolve-qualified op) "clojure.core/await"))
       (check-arity form args 1)
       (named-hir 'await-javascript (lower-expression (car args) environment nil nil nil nil nil t)))
      ((equal op "quote") (check-arity form args 1) (lower-quotation (car args) environment))
      ((equal op "if")
       (check-arity form args 2 3)
       (miriclj.hir::conditional (lower-if-test (first args) environment)
         (lambda () (lower-expression (second args) environment tail))
         (lambda () (if (third args) (lower-expression (third args) environment tail) (constant-hir nil)))))
      ((equal op "do") (lower-body args environment tail))
      ((equal op "let*") (lower-let form args environment tail nil))
      ((equal op "letfn*") (lower-letfn form args environment tail))
      ((equal op "loop*") (lower-let form args environment tail t))
      ((equal op "recur")
       (unless (and tail *recurrence*) (syntax-error-at :recur form "recur requires an enclosing tail position"))
       (let ((arity (length (cdr *recurrence*))))
         (unless (= arity (length args))
           (syntax-error-at :recur form "recur expects ~D argument~:P, got ~D" arity (length args))))
       ;; Finish every operand, in order, before changing any slot.
       (let ((values (exprs args environment)))
         (unless (eq *recurrence-site* miriclj.hir::*hir-origin*)
           (miriclj.hir::resume-site *recurrence-site*))
         (loop for slot in (cdr *recurrence*) for value in values do
           (miricl-compiler::hir-write-variable (caar slot) value slot))
         (miriclj.hir::hir-terminate :jump nil (list (car *recurrence*))))
       nil)
      ((equal op "fn*") (lower-fn form args environment))
      ((equal op "miriclj.internal/javascript-this")
       (check-arity form args 0)
       (if *javascript-this* (funcall *javascript-this*) (constant-hir :js-undefined)))
      ((equal op "def") (lower-def form args environment nil))
      ((equal op "miriclj.internal/defn") (lower-def form args environment t))
      ((equal op "miriclj.internal/defmacro") (lower-language-macro form environment))
      ((equal op "miriclj.internal/defprotocol") (lower-protocol form args))
      ((equal op "miriclj.internal/definterface") (lower-interface form args))
      ((equal op "miriclj.internal/proxy") (lower-proxy form args environment))
      ((equal op "miriclj.internal/deftype") (lower-type form args :type))
      ((equal op "miriclj.internal/defrecord") (lower-type form args :record))
      ((equal op "miriclj.internal/reify") (lower-reify form args environment))
      ((equal op "miriclj.internal/extend-type") (lower-extend-type form args environment))
      ((equal op "miriclj.internal/extend-protocol") (lower-extend-protocol form args environment))
      ((equal op "miriclj.internal/reduce-storage-or") (lower-storage-call form args environment tail :reduce))
      ((equal op "miriclj.internal/mapped-sequence-or") (lower-storage-call form args environment tail :map))
      ((equal op "miriclj.internal/lazy-walk-or") (lower-storage-call form args environment tail :walk))
      ((equal op "miriclj.internal/last-storage-or") (lower-storage-call form args environment tail :last))
      ((equal op "var") (check-arity form args 1) (lower-var-object (first args) t))
      ((equal op "miriclj.internal/ns") (lower-ns form args))
      ((equal op "throw")
       (check-arity form args 1)
       (named-hir 'throw-value (lower-expression (first args) environment nil) (or restarts (constant-hir nil))))
      ((equal op "try") (lower-try form args environment))
      ((equal op "miriclj.internal/handler-bind") (lower-handler-bind form args environment))
      ((equal op "miriclj.internal/restart-case")
       (check-arity form args 1 nil)
       (let ((*recurrence* nil)) (lower-with-restarts (list (car args)) (cdr args) environment)))
      ((and restarts op (= 1 (length args))
            (member (resolve-qualified op) '("clojure.core/signal" "clojure.core/error") :test #'equal))
       (multiple-value-bind (slot index direct worker canonical)
           (named-call-target op environment 1)
         (declare (ignore direct worker))
         (let* ((specialized (and slot canonical))
                (callable (lower-named-operator (car items) environment slot index specialized))
                (condition (lower-expression (car args) environment nil)))
           (if specialized
               (named-hir 'signal-condition-value condition
                          (constant-hir (eq canonical 'miriclj.user::|clojure.core/error|)) restarts)
               (named-hir 'invoke-protected-signaller callable condition restarts)))))
      ((dot-name-p op) (lower-dot form environment awaited))
      ((or (equal op "new") (constructor-name-p op)) (lower-construction form args environment))
      ((equal op "set!")
       (let* ((place (first args)) (binding (mutable-field-place place environment)))
         (cond (binding
                (check-arity form args 2)
                (named-hir 'write-type-field (lower-field-receiver binding environment)
                           (constant-hir (form-value place)) (lower-expression (second args) environment nil)))
               ((and (= 2 (length args)) (eq :symbol (form-kind place)) (not (js-name-p (form-value place))))
                (when (lexical-binding (form-value place) environment)
                  (compile-error-at place "Cannot assign to a local binding"))
                (named-hir 'set-bound-var (lower-var-object place)
                           (lower-expression (second args) environment nil)))
               (t (lower-foreign-set form args environment)))))
      ((js-name-p op) (lower-foreign-global-call form op args environment awaited))
      ((direct-index-chain-p op args environment) (lower-index-chain form op args environment))
      (t (lower-invocation items op environment as-test awaited lazy-link)))))

(defun expanded-expression (form environment)
  ;; Preserve the actual condition and its restarts. LANGUAGE-EXPAND binds
  ;; the phase before invoking the hook or expander, including on failure.
  (language-expand form (mapcar (lambda (pair) (symbol-name (car pair))) environment)))

(defun marked-source-p (form)
  ;; Retain only the written expression. A child carrying metadata can
  ;; turn debugging off, even on the same line. Its own lowering decides
  ;; what to retain. Skip large or generated wrappers conservatively.
  (let ((left 64))
    (labels ((visit (node depth)
               (and (not (form-generated-p node)) (plusp (decf left)) (< depth 16)
                    (or (zerop depth) (not (form-meta node)))
                    (case (form-kind node)
                      (:keyword (not (equal (form-value node) "miriclj/debug")))
                      ((:literal :symbol) t)
                      (t (loop for child in (form-value node) always (visit child (1+ depth))))))))
      (if (form-generated-p form)
          ;; A generated inner operation can inherit the written macro
          ;; invocation. Only the exact original range may supply text.
          (loop for step in *diagnostic-steps* repeat 12
                for source = (expansion-step-source step)
                when (and source (not (form-generated-p source))
                          (eq (form-stamp source) (form-stamp form))
                          (eql (form-start source) (form-start form))
                          (eql (form-end source) (form-end form)))
                  return (visit source 0))
          (visit form 0)))))

(defun clojure-location (kind &optional helper)
  (when (and *diagnostic-excerpt-budget* *diagnostic-form* (plusp miricl-compiler::*hir-location-budget*)
             ;; The top-level initializer is created before a definition's
             ;; own overrides are applied. Its body supplies its positions.
             (not (and (eq kind :definition) (eq *diagnostic-role* :toplevel))))
    (let ((level (source-debug-level)) (temporary (eq *diagnostic-role* :toplevel)))
      (when (or temporary (plusp level))
        (let* ((form (written-form)) (reader *diagnostic-reader*)
               (same (and reader (eq (source-reader-stamp reader) (form-stamp form))))
               (marked (and (not temporary) same (eq form *diagnostic-form*)
                            (eq *debug-region* t) (eq kind :operation)
                            (plusp *diagnostic-excerpt-budget*)
                            (form-start form) (form-end form) (marked-source-p form)
                            (source-excerpt (source-reader-text reader) (source-reader-base reader)
                                            (form-start form) (form-end form))))
               (steps (loop with names = nil for step in *diagnostic-steps* repeat 12
                            do (push (expansion-step-operator step) names) finally (return names))))
          (when marked
            (decf *diagnostic-excerpt-budget* (length (getf marked :excerpt)))
            (when (minusp *diagnostic-excerpt-budget*) (setq marked nil)))
          (miricl-compiler::make-hir-location
            (if temporary 0 level) :clojure (if helper :helper *diagnostic-role*) kind
            (and same (form-file form)) (and same (source-reader-revision reader))
            (form-start form) (form-end form) (form-line form) (form-column form)
            (or *diagnostic-name* "top level") *diagnostic-arity*
            (getf marked :excerpt) (getf marked :excerpt-start) steps))))))

(defun debug-site-description (form expanded)
  ;; This stepping label is separate from the retained location and its
  ;; optional excerpt. HIR mode alone does not request source retention.
  (let ((operator (or (operator-name form) (operator-name expanded))))
    (list 'debug-site *current-namespace*
          (format nil "~A:~D:~D ~A" (diagnostic-text (form-file form) 512)
                  (form-line form) (form-column form)
                  (if operator (diagnostic-text operator 96) (form-kind expanded)))
          (or *diagnostic-name* "top level"))))

(defun at-expression (form expanded environment emitter &optional restarts)
  (let* ((*diagnostic-form* (if (and (form-start expanded) (not (form-generated-p expanded))) expanded form))
         (description (when (or (eq *debug-region* t)
                                (and (eq *debug-region* :step) (plusp miriclj.hir::*ordinary-debug-level*)))
                        (setf *debug-requested* t)
                        (debug-site-description *diagnostic-form* expanded))))
    ;; An optional source debugger can emit a post-value observation here,
    ;; before AT-ORIGIN restores the enclosing expression's lexical scope.
    (miriclj.hir::at-origin description environment
      (if (and description *debug-expression-hook*)
          ;; A direct restart association is a value of this HIR function.
          ;; Its emitter must stay in this function, outside helper thunks.
          (lambda () (funcall *debug-expression-hook* form expanded environment emitter (and restarts t)))
          emitter)
      *native-disassembly*)))

(defun lower-expression (form environment tail &optional expanded restarts as-test callback awaited initializer lazy-link)
  (when (>= *expansion-depth* 128) (compile-error-at form "Expression nesting limit exceeded"))
  (let* ((*expansion-depth* (1+ *expansion-depth*))
         (*diagnostic-steps* *diagnostic-steps*)
         (*diagnostic-form* form)
         (expanded (or expanded (expanded-expression form environment)))
         (*debug-region* (expression-option form expanded "miriclj/debug" *debug-region*))
         (*native-disassembly* (expression-option form expanded "miriclj/native-disassembly" *native-disassembly*))
         (kind (form-kind expanded)) (value (form-value expanded)))
    ;; Definitions apply the merged name/attribute-map policy to their own
    ;; entry as well as their body. A false override can stay entirely native.
    (when (member (operator-name expanded) '("def" "miriclj.internal/defn" "miriclj.internal/defmacro")
                  :test #'equal)
      (return-from lower-expression (lower-call expanded environment tail)))
    (at-expression form expanded environment
      (lambda ()
        (case kind
          (:literal (constant-hir value))
          ;; As for quoted data, MAKE-LOAD-FORM re-interns the keyword
          ;; when a compiled library is loaded in a different image.
          (:keyword (constant-hir (keyword-value value)))
          (:symbol (if (js-name-p value) (lower-foreign-path (js-path expanded value))
                   (let ((binding (lexical-binding value environment)))
                     (cond ((mutable-field-place expanded environment)
                            (named-hir 'type-field (lower-field-receiver (mutable-field-place expanded environment) environment)
                                       (constant-hir value)))
                           (binding (miriclj.hir::hir-read-variable (car binding) environment))
                           ((lower-module-value value))
                           ((and (find #\. value)
                                 (or (gethash value *generated-class-names*)
                                     (member value *pending-class-names* :test #'equal)))
                            (named-hir 'lookup-generated-class (constant-hir value)))
                           ((let ((entry (resolved-builtin-type value)))
                              (when entry (constant-hir (third entry)))))
                           (t
                            (multiple-value-bind (key var) (known-var-key expanded nil environment)
                              (when (and var (clj-var-macro-p var)
                                         (not (member (symbol-name key) *pending-names* :test #'equal)))
                                (compile-error-at expanded "Cannot take the value of macro ~A" (symbol-name key)))
                              (lower-var-reference key var)))))))
          (:list
           (cond ((and initializer (equal (operator-name expanded) "fn*"))
                  (lower-fn expanded (cdr value) environment nil nil initializer))
                 ((and callback (not *debug-region*) (not *native-disassembly*)
                       (not (form-meta form)) (not (form-meta expanded))
                       (equal (operator-name expanded) "fn*")
                       (second value) (eq (form-kind (second value)) :vector)
                       (not (form-meta (second value)))
                       (null (form-value (second value))))
                  (lower-fn expanded (cdr value) environment callback))
                 (t (lower-call expanded environment tail restarts (unless *debug-region* as-test) awaited
                                (unless (or (form-meta form) (form-meta expanded)) lazy-link)))))
          ((:js-array :js-object) (lower-js-literal expanded environment nil))
          ((:vector :map :set :queue)
           (let ((collection (emit-data kind (exprs value environment))))
             (if (form-meta expanded) (named-hir 'with-value-meta collection (constant-hir (form-meta expanded)))
                 collection)))
          (otherwise (compile-error-at expanded "Unsupported form ~S" kind))))
      restarts)))

(defun form-payload (form expanded debug &optional local-names source-file required batch)
  (let ((*direct-linking* (direct-linking-option form)) (*binding-origins* nil)
        (*diagnostic-form* form) (*diagnostic-phase* :compile-syntax-check)
        (*diagnostic-name* nil) (*diagnostic-arity* nil) (*diagnostic-role* :toplevel)
        (*recurrence* nil) (*definition-name* nil) (*pending-names* nil) (*javascript-this* nil)
        (*async-function* nil)
        (*predeclared-vars* nil) (*pending-protocols* nil) (*pending-class-names* nil)
        (*expansion-depth* 0) (*macro-expansions-left* 4096)
        (*debug-region* debug) (*debug-requested* nil)
        (*native-disassembly* (if (eq *native-disassembly* :namespace)
                                  (namespace-option form "miriclj/native-disassembly") *native-disassembly*)))
    (values (miriclj.hir::payload 'submission (when local-names '(locals))
              (lambda ()
                (let ((environment nil))
                  (when local-names
                    (let ((locals (miriclj.hir::argument 0)))
                      (loop for name in local-names for index from 0 do
                        (setf environment (miriclj.hir::bind-value name
                                           (named-hir 'svref locals (constant-hir index)) environment)))))
                  (flet ((body () (lower-expression form environment t expanded)))
                    (if source-file
                        (named-hir 'execute-source-initializer
                                   (constant-hir batch) (constant-hir source-file)
                                   (constant-hir required)
                                   (miriclj.hir::closure nil nil #'body))
                        (body))))))
            *predeclared-vars* *debug-requested*)))

(defun process-top-level (source action &optional sequence-hook)
  ;; At file or REPL top level, complete each child of DO before expanding its
  ;; successor. Macros, namespace changes and compiler switches are then live.
  (let ((*macro-expansions-left* 4096) (remaining 65536))
    (labels ((visit (form depth hook)
               (when (or (> depth 128) (minusp (decf remaining)))
                 (compile-error-at form "Top-level form expansion limit exceeded"))
               (let* ((*diagnostic-form* form) (*diagnostic-phase* :compile-syntax-check)
                      (*diagnostic-steps* *diagnostic-steps*)
                      (expanded (expanded-expression form nil)))
                 (if (equal (operator-name expanded) "do")
                     (let ((*debug-region* (expression-option form expanded "miriclj/debug" *debug-region*))
                           (*native-disassembly* (expression-option form expanded "miriclj/native-disassembly" *native-disassembly*)))
                       ;; A top-level DO has no HIR instruction of its own.
                       ;; Let a debugger scope its children without expanding
                       ;; them in advance or resetting the traversal limits.
                       (flet ((children (next-hook)
                                (loop with result = nil for child in (cdr (form-value expanded))
                                      do (setf result (visit child (1+ depth) next-hook))
                                      finally (return result))))
                         (if hook (funcall hook form expanded #'children) (children nil))))
                     (funcall action form expanded)))))
      (visit source 0 sequence-hook))))

(defun eval-expanded-form (form expanded)
  (multiple-value-bind (function declarations)
      (multiple-value-bind (wire declarations debug)
          (form-payload form expanded (effective-debug-region form))
        (let ((*diagnostic-phase* :compilation)
              ;; The initializer has operation sites but no definition of
              ;; its own. Preserve those transient sites at ordinary DEBUG.
              (miricl-compiler::*hir-transient-locations* t))
          (values (if (or debug (eq *evaluation-mode* :hir))
                      (miricl-compiler:load-hir-code wire)
                      (miricl-compiler::compile-native-hir wire :name 'submission))
                  declarations)))
    ;; Compilation declares Vars even in untaken branches. Commit declarations
    ;; only once the checked payload has produced an executable function.
    (mapc #'intern-var declarations)
    (let ((*diagnostic-phase* :execution))
      (funcall function))))

(defun eval-form (form *evaluation-mode* &optional (*debug-region* (if (eq *evaluation-mode* :hir) :step :namespace))
                                                  (*native-disassembly* :namespace) sequence-hook)
  (process-top-level form #'eval-expanded-form sequence-hook))

(defun default-evaluation-mode ()
  ;; The runtime advertises its native module loader through compiler service 21.
  (if (miricl-compiler::compiler-primitive 21 nil) :native :hir))

(defun eval-code-value (value &optional (debug (if (eq (or *evaluation-mode* (default-evaluation-mode)) :hir)
                                                  :step :namespace)) (listing :namespace))
  (with-evaluation-depth
    (let* ((*diagnostic-reader* nil) (*diagnostic-form* nil)
           (miricl-compiler::*hir-request-key* nil)
           (*diagnostic-steps* *diagnostic-steps*) (*diagnostic-operation* :eval)
           (code (expand-code-value value nil)))
      (cond
        ((or (kindp code :list) (kindp code :seq))
         (let* ((cursor (seq-value code)) (operator (seq-first cursor))
                (debug (region-option nil (value-meta value) "miriclj/debug" debug))
                (debug (if (eq value code) debug (region-option nil (value-meta code) "miriclj/debug" debug)))
                (listing (region-option nil (value-meta value) "miriclj/native-disassembly" listing))
                (listing (if (eq value code) listing (region-option nil (value-meta code) "miriclj/native-disassembly" listing))))
           (cond ((null cursor) code)
                 ;; Top-level do reads definitions and changes of namespace from
                 ;; preceding evaluations, including macros defined in the do.
                 ((and (named-value-p operator) (eq (named-value-kind operator) :symbol)
                       (equal "do" (named-value-text operator)))
                  (loop with result = nil
                        for item = (seq-next cursor) then (seq-next item) while item
                        for count from 0 do
                          (when (>= count 65536) (raise-clj :compile "Too many forms in eval do"))
                          (setf result (eval-code-value (seq-first item) debug listing))
                        finally (return result)))
                 (t (eval-code-form code debug listing)))))
        ((or (collection-p code) (js-literal-code-p code)
             (and (named-value-p code) (eq (named-value-kind code) :symbol)))
         (eval-code-form code debug listing))
        (t code)))))

(defun eval-code-form (code debug listing)
  (eval-form (value-form code (make-form :file "<eval>" :line 1 :column 1))
             (or *evaluation-mode* (default-evaluation-mode)) debug listing))

(defcore-forward "eval" (1 1) eval-code-value)

(defvar *repl-namespace* nil)

(defun live-repl-namespace (previous)
  ;; A new command-line namespace can supersede the saved selection.
  ;; For an unchanged name, a replacement in another session is not ours.
  (let ((owner (gethash *current-namespace* *namespaces*)))
    (if (and owner (or (null previous) (eq previous owner)
                       (not (equal *current-namespace* (named-value-text (clj-namespace-name previous))))))
        owner
        (progn (setf *current-namespace* "user") (intern-namespace "user")))))

(defun submission-bindings (&optional interactive)
  ;; A submission binds *ns* and the compiler switch around reading and
  ;; evaluating successive forms. Nested eval sees the caller's cells.
  (let ((ns (gethash 'miriclj.user::|clojure.core/*ns*| *vars*))
        (assert (gethash 'miriclj.user::|clojure.core/*assert*| *vars*))
        (bindings *var-bindings*))
    (when (and ns (not (assoc ns bindings)))
      (push (cons (mark-var-bound ns) (if interactive (live-repl-namespace *repl-namespace*)
                                         (intern-namespace *current-namespace*))) bindings))
    (when (and assert (not (assoc assert bindings)))
      (push (cons (mark-var-bound assert) (clj-var-root assert)) bindings))
    bindings))

(defun eval-source (source &key (mode (default-evaluation-mode)) (file "<repl>") editor-file
                                revision (start 0) (line 1) (column 1) print-result
                                consume interactive (read-cond :allow))
  "Read and evaluate Clojure SOURCE in order and return the last result.
MODE selects :NATIVE or :HIR. PRINT-RESULT returns the result as text.
When supplied, CONSUME receives each form and a thunk that evaluates it."
  (unless (and (stringp source) (stringp file))
    (raise-clj :reader "eval-source requires source text and a file name string"))
  (unless (and (typep start '(unsigned-byte 30)) (typep (+ start (length source)) '(unsigned-byte 30))
               (typep line '(integer 1 #x3fffffff)) (typep column '(integer 1 #x3fffffff))
               (or (null revision) (typep revision '(unsigned-byte 30))
                   (and (stringp revision) (<= (length revision) 128))))
    (raise-clj :reader "Invalid Clojure source position or revision"))
  (unless (member mode '(:hir :native)) (raise-clj :compile "Unknown evaluation mode"))
  (unless (member read-cond '(:allow :preserve)) (raise-clj :reader "Unknown reader conditional mode"))
  (let ((reader (make-source-reader source (copy-seq file))) (result nil)
        (*var-bindings* (submission-bindings interactive)))
    (setf (source-reader-editor-file-p reader) editor-file
          (source-reader-base reader) start (source-reader-line reader) line
          (source-reader-column reader) column
          (source-reader-revision reader) (if (stringp revision) (copy-seq revision) revision))
    (with-clojure-diagnostics (reader :eval)
      ;; A consumer can report each result or recover from an evaluation
      ;; error. Reading stays here so changes of namespace, macros and Vars
      ;; are visible when the next form is read.
      (with-binding-scope
        (loop for form = (read-form reader read-cond) while form do
          (setf *diagnostic-form* form
                result (if consume
                           (let ((current form))
                             (funcall consume current (lambda () (eval-form current mode))))
                           (eval-form form mode)))))
      (if print-result
          (let ((*diagnostic-phase* :print-eval-result))
            (if *print-pretty*
                (with-output-to-string (stream) (write-pprint result stream nil))
                (pr-value result)))
          result))))

(export 'eval-source)
