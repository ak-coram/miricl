;;;; Navigate live Var references, protocol declarations and multimethod tables.
(in-package #:miriclj.nrepl)

(defun xref-class (var)
  ;; A generated name can outlive its Var. Conversely a Var containing
  ;; somebody else's class or protocol is not a second declaration.
  (let* ((name (miriclj::clj-var-qualified-name var))
         (root (miriclj::clj-var-root var))
         (class (cond ((miriclj::clj-protocol-p root)
                       (and (equal name (miriclj::clj-protocol-name root))
                            (miriclj::clj-protocol-interface root)))
                      ((miriclj::protocol-interface-p root)
                       (let ((owner (miriclj::protocol-interface-owner root)))
                         (and owner (equal name (miriclj::clj-protocol-name owner)) root)))
                      ((gethash root miriclj::*concrete-types*)
                       (and (equal name (symbol-name (class-name root))) root)))))
    (and class (eq var (miriclj::find-var name))
         (eq class (gethash (miriclj::generated-class-name name) miriclj::*generated-class-names*))
         class)))

(defun xref-declarations ()
  ;; Keep each source attached to the same generation as the root. Do
  ;; the metadata walk, method lookup and rendering outside the snapshot.
  (miricl-threads:without-interrupts
    (loop for var being the hash-values of miriclj::*vars*
          for class = (and (miriclj::clj-var-p var) (xref-class var))
          when class collect (list class (miriclj::clj-var-root var)
                                    (miriclj::reference-state-meta (miriclj::clj-var-state var))))))

(defun xref-source-file-p (file)
  ;; CIDER accepts both absolute and project-relative paths here.
  (and (stringp file) (plusp (length file)) (char/= #\< (char file 0))))

(defun xref-location (result file line column &optional (require-line t))
  (when (and (xref-source-file-p file) (or (not require-line) (typep line '(integer 1 2147483647))))
    (setf (gethash "file" result) file (gethash "file-url" result) file)
    (when (typep line '(integer 1 2147483647)) (setf (gethash "line" result) line))
    (when (typep column '(integer 1 2147483647)) (setf (gethash "column" result) column)))
  result)

(defun xref-data (name meta &optional kind)
  (let* ((fields (stored-meta-fields meta))
         (file (gethash "file" fields))
         (doc (gethash "doc" fields))
         (result (dict "name" name)))
    (when (and (eq kind :protocol) (miriclj::truthy-p (gethash "private" fields)))
      (return-from xref-data nil))
    (when (and kind (stringp doc))
      (setf (gethash "doc" result) (subseq doc 0 (position #\Newline doc))))
    (xref-location result file (gethash "line" fields) (gethash "column" fields) (eq kind :function))))

(defun xref-implements-p (class protocol)
  ;; Match extends? on a class, not the fallback selected for an
  ;; instance. EXTEND copies the protocol but retains its interface.
  (or (miriclj::directly-implements-p (gethash class miriclj::*concrete-types*) protocol)
      (assoc class (miriclj::clj-protocol-extensions protocol))))

(defun xref-sort (entries)
  (sort entries #'string< :key (lambda (entry) (gethash "name" entry))))

(defun xref-implementers (protocol declarations)
  (let ((result nil))
    (loop for (class nil meta) in declarations do
      (when (xref-implements-p class protocol)
        (push (xref-data (miriclj::language-class-name class) meta) result)))
    ;; Built-in classes have a guest name, but no guest source. NIL is
    ;; an extension target too, though it doesn't name a class.
    (loop for (class) in (miriclj::clj-protocol-extensions protocol)
          when (miriclj::builtin-class-entry class)
            do (push (dict "name" (miriclj::language-class-name class)) result))
    (xref-sort result)))

(defun xref-type (sym var declarations)
  (let ((generated (gethash sym miriclj::*generated-class-names*)))
    (cond (generated (and (assoc generated declarations) generated))
          (var (let ((value (miriclj::clj-var-root var)))
                 (cond ((miriclj::unbound-root-p value) nil)
                       ((miriclj::language-class-p value) value)
                       (t (miriclj::language-class value)))))
          (t (miriclj::builtin-class-key sym)))))

(defun xref-protocols (declarations class method)
  (xref-sort
    (loop for (interface protocol meta) in declarations
          for entry = (when (and (miriclj::clj-protocol-p protocol)
                                 (if method (miriclj::find-protocol-method protocol method)
                                     (and class (or (eq interface class)
                                                    (xref-implements-p class protocol)))))
                        (xref-data (miriclj::clj-protocol-name protocol) meta :protocol))
          when entry collect entry)))

(defun record-xref (kind operand)
  ;; LOWER-FN gives each expression a fresh name shared by every arity,
  ;; its runtime closures and WITH-META copies. Keep just the written
  ;; coordinates and Var literals, never the reader, source text or HIR.
  (when (and (eq miriclj::*vars* miriclj::*primary-vars*) (not miriclj::*library-direct-links*))
    (when (eq kind :function)
      ;; The FN generated by DEFMETHOD inherits its invocation's range.
      (let* ((form (miriclj::definition-source-form))
             (file (and form (miriclj::source-reader-file miriclj::*diagnostic-reader*))))
        (when (xref-source-file-p file)
          (setf (get operand 'function-source)
                (list file (miriclj::form-line form) (miriclj::form-column form)))))
      (return-from record-xref nil))
    ;; Nested functions also contribute to their enclosing functions.
    ;; The expression depth limit is 128. TRY and debugger thunks can
    ;; introduce several anonymous HIR parents per expression.
    (loop repeat 512
          for fn = miriclj.hir::*hir-function* then parent
          for parent = (miricl-compiler::hir-function-parent fn)
          for name = (miricl-compiler::hir-function-name fn)
          while parent
          when (and name (symbolp name) (not (symbol-package name))) do
            (let ((refs (or (get name 'var-references)
                            (setf (get name 'var-references) (make-hash-table :test 'eq :size 4)))))
              (unless (eq refs :overflow)
                (setf (gethash operand refs) t)
                ;; Drop the entire set on overflow. Indexing must never
                ;; prevent a valid function from being defined.
                (when (> (hash-table-count refs) 1024)
                  (setf (get name 'var-references) :overflow)))))))

(defun xref-function-property (function property)
  (let ((name (and (miriclj::clj-function-p function) (miriclj::clj-function-name function))))
    (and name (symbolp name) (not (symbol-package name)) (get name property))))

(defun xref-function-snapshot ()
  ;; Snapshot identities and persistent tables together. Walk them only
  ;; after scheduling resumes, with no user dispatch or source replay.
  (miricl-threads:without-interrupts
    (when (> (hash-table-count miriclj::*vars*) *item-limit*)
      (error "Var registry exceeds the cross-reference limit."))
    (loop for key being the hash-keys of miriclj::*vars* using (hash-value var)
          when (symbolp key) collect
            (let* ((root (or (cdr (active-var-trace var)) (miriclj::clj-var-root var)))
                   (multi (miriclj::clj-multifn-p root)))
              (list key var (miriclj::reference-state-meta (miriclj::clj-var-state var))
                    (if multi (miriclj::clj-multifn-dispatch root) root)
                    (and multi (car (miriclj::clj-multifn-tables root))))))))

(defun xref-source< (a b)
  (dolist (field '("file" "line" "column" "name"))
    (let* ((default (if (or (equal field "line") (equal field "column")) 0 ""))
           (x (gethash field a default)) (y (gethash field b default)))
      (unless (equal x y) (return (if (stringp x) (string< x y) (< x y)))))))

(defun xref-functions (var callers-p)
  (unless var (return-from xref-functions nil))
  (let* ((rows (xref-function-snapshot))
         (target (find var rows :key #'second))
         (selected (make-hash-table :test 'eq))
         (remaining (* 8 *item-limit*)))
    (unless target (return-from xref-functions nil))
    (labels ((charge (count)
               (when (minusp (decf remaining count)) (error "Cross-reference scan limit exceeded.")))
             (visit (owner function)
               (let ((refs (xref-function-property function 'var-references)))
                 ;; Match a literal Var by identity, even after redefinition.
                 ;; A pending forward reference instead follows its key, even
                 ;; after unmapping and interning a fresh Var under that key.
                 (when (hash-table-p refs)
                   (if callers-p
                       (when (or (gethash var refs) (gethash (first target) refs))
                         (setf (gethash owner selected) t))
                       (progn
                         (charge (hash-table-count refs))
                         (loop for operand being the hash-keys of refs do
                           (setf (gethash operand selected) t)))))))
             (scan (row)
               (destructuring-bind (key owner meta function methods) row
                 (declare (ignore key))
                 (when (miriclj::kindp meta :map) (charge (miriclj::value-count meta)))
                 (let ((test (and meta (gethash "test" (stored-meta-fields meta)))))
                   (if (miriclj::clj-function-p test)
                       (visit owner test)
                       (progn
                         (visit owner function)
                         (when methods
                           (charge (miriclj::value-count methods))
                           (let ((iterator (miriclj::unordered-iterator methods)))
                             (loop while (funcall iterator :more?) do
                               (visit owner (nth-value 1 (funcall iterator :get))))))))))))
      (if callers-p (mapc #'scan rows) (scan target))
      (sort (loop for (key owner meta) in rows
                  when (or (gethash key selected) (gethash owner selected))
                    collect (xref-data (miriclj::clj-var-qualified-name owner) meta :function))
            #'xref-source<))))

(defun xref-dispatch-label (value)
  ;; Never reflect on a JavaScript proxy, even as part of a composite
  ;; key. The bounded debugger printer skips records and lazy sequences.
  (let ((remaining 128))
    (labels ((plain-p (item depth)
               (and (plusp depth) (plusp (decf remaining))
                    (not (miriclj::foreign-value-p item))
                    (or (not (miriclj::collection-p item))
                        (miriclj::kindp item :seq)
                        (loop for cursor = (miriclj::seq-value item) then (miriclj::seq-next cursor)
                              while cursor always (plain-p (miriclj::seq-first cursor) (1- depth)))))))
      (if (plain-p value 8) (miriclj::debug-value-text value) "#<opaque>"))))

(defun xref-multimethod (multi)
  ;; Read each key and the actual installed function together. Even
  ;; distinct keys with identical printed labels keep their own sites.
  (flet ((label (row) (gethash "dispatch-value" row)))
    (let* ((methods (car (miriclj::clj-multifn-tables multi)))
           (iterator (miriclj::unordered-iterator methods))
           (rows (loop while (funcall iterator :more?) collect
                   (multiple-value-bind (key method) (funcall iterator :get)
                     (let ((row (dict "dispatch-value" (xref-dispatch-label key)))
                           (site (xref-function-property method 'function-source)))
                       (if site (apply #'xref-location row site) row))))))
      (setf rows (sort rows #'string< :key #'label))
      (dict "kind" "multimethod" "dispatch-values" (mapcar #'label rows) "impls" rows))))

(defun cider-xref (job op ns)
  (let* ((method-p (equal op "cider/protocols-with-method"))
         (key (if method-p "method" "sym"))
         (name (field job key)))
    (unless (and (stringp name) (plusp (length name)))
      (error "Expected a nonempty string for ~A." key))
    (let* ((var (and (not method-p) (gethash ns miriclj::*namespaces*)
                     (miriclj::resolved-var ns nil (miriclj::%name :symbol name))))
           (root (and var (miriclj::clj-var-root var))))
      (cond (method-p
             (dict "protocols-with-method" (xref-protocols (xref-declarations) nil name)))
            ((equal op "cider/fn-refs") (dict "fn-refs" (xref-functions var t)))
            ((equal op "cider/fn-deps") (dict "fn-deps" (xref-functions var nil)))
            ((equal op "cider/type-protocols")
             (let ((declarations (xref-declarations)))
               (dict "type-protocols" (xref-protocols declarations (xref-type name var declarations) nil))))
            (t
             (dict "who-implements"
                   (cond ((miriclj::clj-multifn-p root) (xref-multimethod root))
                         ((and (miriclj::clj-protocol-p root) (xref-class var))
                          (dict "kind" "protocol" "impls" (xref-implementers root (xref-declarations))))
                         (t (dict "kind" "other")))))))))

(register "cider/who-implements" 'queue-cider-query "Find loaded protocol implementations or multimethods."
          (dict "sym" "Protocol or multimethod.") (dict "ns" "Resolution namespace.")
          (dict "who-implements" "Kind and implementations or dispatch values."))
(register "cider/type-protocols" 'queue-cider-query "Find protocols implemented by a type."
          (dict "sym" "Type name or Var.") (dict "ns" "Resolution namespace.")
          (dict "type-protocols" "Protocols and available source locations."))
(register "cider/protocols-with-method" 'queue-cider-query "Find protocols declaring a method."
          (dict "method" "Unqualified method name.") (dict)
          (dict "protocols-with-method" "Protocols and available source locations."))
(register "cider/fn-refs" 'queue-cider-query "Find loaded functions referring to a Var."
          (dict "sym" "Var name.") (dict "ns" "Resolution namespace.")
          (dict "fn-refs" "Referring Vars and available source locations."))
(register "cider/fn-deps" 'queue-cider-query "Find Vars referenced from a loaded function."
          (dict "sym" "Function name.") (dict "ns" "Resolution namespace.")
          (dict "fn-deps" "Referenced Vars and available source locations."))
