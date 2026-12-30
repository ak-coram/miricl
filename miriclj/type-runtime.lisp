;;;; Receiver-specialized operations for Clojure protocols and host interfaces.
(in-package :miriclj)

(defstruct clj-protocol name doc methods metadata-p extensions interface)
(defstruct protocol-interface name owner)
(defvar *generated-class-names* (make-hash-table :test 'equal))
(defun generated-class-name (qualified)
  (substitute #\. #\/ (substitute #\_ #\- qualified)))
(defstruct protocol-method name doc arities entries)
(defstruct concrete-type fields owners kind hints mutable methods (superclass :object-class) bases supers)
(defvar *concrete-types* (make-hash-table :test 'eq))

(defun find-protocol-method (protocol name)
  (find name (clj-protocol-methods protocol) :key #'protocol-method-name :test #'equal))

(defgeneric protocol-lookup-two (receiver key))
(defgeneric protocol-lookup-three (receiver key default))
(defmethod protocol-lookup-two (receiver key) (built-in-value-get receiver key))
(defmethod protocol-lookup-three (receiver key default) (built-in-value-get receiver key default))

(defvar *lookup-interface*
  (make-clj-protocol :name "clojure.lang.ILookup"
    :methods (list (make-protocol-method :name "valAt" :arities '(2 3)
                     :entries (list (cons 2 #'protocol-lookup-two) (cons 3 #'protocol-lookup-three))))))
(defvar *invocation-interface*
  (make-clj-protocol :name "clojure.lang.IFn"
    :methods (list (make-protocol-method :name "invoke" :arities (loop for i from 1 to 22 collect i))
                   (make-protocol-method :name "applyTo" :arities '(2)))))
(defvar *deref-interface*
  (make-clj-protocol :name "clojure.lang.IDeref"
    :methods (list (make-protocol-method :name "deref" :arities '(1)))))
(defvar *blocking-deref-interface*
  (make-clj-protocol :name "clojure.lang.IBlockingDeref"
    :methods (list (make-protocol-method :name "deref" :arities '(3)))))
(defvar *pending-interface*
  (make-clj-protocol :name "clojure.lang.IPending"
    :methods (list (make-protocol-method :name "isRealized" :arities '(1)))))
(defvar *counted-interface*
  (make-clj-protocol :name "clojure.lang.Counted"
    :methods (list (make-protocol-method :name "count" :arities '(1)))))
(defvar *indexed-interface*
  (make-clj-protocol :name "clojure.lang.Indexed"
    :methods (list (make-protocol-method :name "nth" :arities '(2 3))
                   (make-protocol-method :name "count" :arities '(1)))))
(defvar *seqable-interface*
  (make-clj-protocol :name "clojure.lang.Seqable"
    :methods (list (make-protocol-method :name "seq" :arities '(1)))))
(defvar *reversible-interface*
  (make-clj-protocol :name "clojure.lang.Reversible"
    :methods (list (make-protocol-method :name "rseq" :arities '(1)))))
(defvar *kv-reduce-interface*
  (make-clj-protocol :name "clojure.lang.IKVReduce"
    :methods (list (make-protocol-method :name "kvreduce" :arities '(3)))))
(defvar *reduce-init-interface*
  (make-clj-protocol :name "clojure.lang.IReduceInit"
    :methods (list (make-protocol-method :name "reduce" :arities '(3)))))
(defvar *comparator-interface*
  (make-clj-protocol :name "clojure.lang.Comparator"
    :methods (list (make-protocol-method :name "compare" :arities '(3)))))
(defvar *closeable-interface*
  (make-clj-protocol :name "clojure.lang.Closeable"
    :methods (list (make-protocol-method :name "close" :arities '(1)))))
(defvar *comparable-interface*
  (make-clj-protocol :name "clojure.lang.Comparable"
    :methods (list (make-protocol-method :name "compareTo" :arities '(2)))))
(defvar *object-methods*
  (make-clj-protocol :name "clojure.lang.Object"
    :methods (list (make-protocol-method :name "toString" :arities '(1)))))

(defun protocol-owner (owner)
  (cond ((equal owner "clojure.lang.ILookup") *lookup-interface*)
        ((equal owner "clojure.lang.IFn") *invocation-interface*)
        ((equal owner "clojure.lang.IDeref") *deref-interface*)
        ((equal owner "clojure.lang.IBlockingDeref") *blocking-deref-interface*)
        ((equal owner "clojure.lang.IPending") *pending-interface*)
        ((equal owner "clojure.lang.Counted") *counted-interface*)
        ((equal owner "clojure.lang.Indexed") *indexed-interface*)
        ((equal owner "clojure.lang.Seqable") *seqable-interface*)
        ((equal owner "clojure.lang.Reversible") *reversible-interface*)
        ((equal owner "clojure.lang.IKVReduce") *kv-reduce-interface*)
        ((equal owner "clojure.lang.IReduceInit") *reduce-init-interface*)
        ((equal owner "clojure.lang.Comparator") *comparator-interface*)
        ((equal owner "clojure.lang.Closeable") *closeable-interface*)
        ((equal owner "clojure.lang.Comparable") *comparable-interface*)
        ((equal owner "clojure.lang.Object") *object-methods*)
        (t (let* ((var (find-var owner)) (root (and var (clj-var-root var))))
             (cond ((clj-protocol-p root) root)
                   ((protocol-interface-p root) (protocol-interface-owner root)))))))

(defun protocol-owner-p (owner) (not (null (protocol-owner owner))))

(defun protocol-signature-p (owner name arity)
  (let* ((protocol (protocol-owner owner))
         (method (and protocol (find-protocol-method protocol name))))
    (and method (member arity (protocol-method-arities method)))))

(defun protocol-identity (protocol)
  (or (clj-protocol-interface protocol) protocol))

(defun directly-implements-p (type protocol)
  (and type protocol
       ;; EXTEND keeps the interface, while a new definition replaces it.
       ;; Built-in method owners have no separate protocol interface.
       (let ((interface (clj-protocol-interface protocol)))
         (if interface (member interface (concrete-type-bases type))
             (member protocol (concrete-type-owners type))))))

(defun method-object (receiver)
  ;; A proxy of Exception is itself a throwable condition. Its reified
  ;; object holds the method closures, which still receive the condition.
  (if (typep receiver 'clj-error) (or (clj-error-proxy receiver) receiver) receiver))

(defmacro lookup-receiver-type (receiver)
  ;; Share the probe with positional dispatch. Read the live registry
  ;; after each CLASS-OF. A throwable proxy supplies the class for its
  ;; reified methods while the condition remains the actual receiver.
  (let ((object (gensym "RECEIVER")))
    `(let ((,object ,receiver))
       (values
         (or (gethash (class-of ,object) *concrete-types*)
             (when (typep ,object 'clj-error)
               (let ((proxy (clj-error-proxy ,object)))
                 (when proxy (gethash (class-of proxy) *concrete-types*)))))))))

(defun receiver-type (receiver)
  (lookup-receiver-type receiver))

(defun implements-protocol-p (receiver protocol)
  (directly-implements-p (receiver-type receiver) protocol))

(defun implements-owner-p (receiver owner)
  (implements-protocol-p receiver (protocol-owner owner)))

(defun missing-method (protocol method arity)
  (raise-clj (if (eq protocol *invocation-interface*) :arity :protocol)
             "No implementation of ~A.~A with ~D argument~:P for this receiver"
             (clj-protocol-name protocol) (protocol-method-name method) (1- arity)))

(defun add-receiver-method (gf class function)
  (let ((parameters (miricl-mop:generic-function-lambda-list gf)))
    (add-method gf
      (make-instance (miricl-mop:generic-function-method-class gf)
        :qualifiers nil :lambda-list parameters
        :specializers (cons class (make-list (1- (length parameters)) :initial-element (find-class t)))
        :function (lambda (args next-methods)
                    (declare (ignore next-methods))
                    (values (apply function args)))))))

(defun direct-method (type method arity)
  (and type (cdr (assoc arity (cdr (assoc method (concrete-type-methods type)))))))

(defun dispatch-protocol-fallback (protocol method type args)
  (let ((arity (length args)) (receiver (car args)))
    (unless (member arity (protocol-method-arities method))
      (raise-clj :arity "~A.~A called with ~D arguments" (clj-protocol-name protocol)
                 (protocol-method-name method) arity))
    ;; Declaring an interface shadows metadata and external extensions
    ;; even when the class omitted this overload.
    (when (directly-implements-p type protocol) (missing-method protocol method arity))
    (let* ((meta (and (clj-protocol-metadata-p protocol) (value-meta receiver)))
           (from-meta (and meta (value-get meta (%name :symbol
                                       (qualified-name (definition-namespace (clj-protocol-name protocol))
                                                       (protocol-method-name method))))))
           (fn (if (truthy-p from-meta) from-meta
                   (value-get (cdr (external-extension protocol receiver))
                              (keyword-value (protocol-method-name method))))))
      (when (truthy-p fn) (return-from dispatch-protocol-fallback (apply #'invoke-value fn args))))
    (let ((generic (cdr (assoc arity (protocol-method-entries method)))))
      (unless generic (missing-method protocol method arity))
      (values (apply generic args)))))

(defun dispatch-protocol (protocol method args)
  (let* ((type (receiver-type (car args))) (worker (direct-method type method (length args))))
    (if worker (values (apply worker args))
        (dispatch-protocol-fallback protocol method type args))))

(defun call-interface (owner method receiver &rest args)
  (let* ((protocol (protocol-owner owner))
         (descriptor (and protocol (find-protocol-method protocol method))))
    (unless descriptor (raise-clj :protocol "Unknown operation ~A.~A" owner method))
    (dispatch-protocol protocol descriptor (cons receiver args))))

(defun descriptor-list-p (items)
  (and (listp items) (handler-case (list-length items) (type-error () nil))))

(defun local-name-p (name)
  (and (stringp name) (plusp (length name)) (not (find #\/ name))))

(defun definition-namespace (qualified)
  (let ((slash (and (stringp qualified) (position #\/ qualified))))
    (unless (and slash (plusp slash) (local-name-p (subseq qualified (1+ slash))))
      (raise-clj :compile "Expected a namespace-qualified definition name"))
    (subseq qualified 0 slash)))

(defun validate-unique-items (items test label)
  (unless (and (descriptor-list-p items)
               (= (length items) (length (remove-duplicates items :test test))))
    (raise-clj :compile "Expected a list of distinct ~A" label)))

(defmacro positional-protocol-worker (protocol method arity)
  ;; A dispatcher fixes the descriptor and arity. Only the current type
  ;; from the live registry can reuse a direct worker. Reified workers
  ;; still read per-object closures. Leave extensions and metadata live.
  ;; Publish immutable pairs so an interrupt during a fill can at most lose
  ;; a hit. Beyond two types, use the ordinary lookup without allocating.
  `(case ,arity
     ,@(loop for n from 1 to 8
             for args = (loop repeat n collect (gensym "ARG"))
             collect
             `(,n (let ((primary nil) (secondary nil))
                    (lambda ,args
                      (let* ((type (lookup-receiver-type ,(car args)))
                             (one primary) (two secondary)
                             (worker
                               (cond ((null type) nil)
                                     ((eq type (car one)) (cdr one))
                                     ((eq type (car two)) (cdr two))
                                     (t (let ((target (direct-method type ,method ,n)))
                                          (when target
                                            (cond ((not one) (setf primary (cons type target)))
                                                  ((not two) (setf secondary (cons type target)))))
                                          target)))))
                        (if worker (values (funcall worker ,@args))
                            (dispatch-protocol-fallback ,protocol ,method type (list ,@args))))))))
     (otherwise (lambda (&rest args) (dispatch-protocol ,protocol ,method args)))))

(defun protocol-dispatcher (protocol method)
  (let ((arities (protocol-method-arities method)))
    (make-clj-function (protocol-method-name method)
                       (loop for n in arities
                             collect (cons n (positional-protocol-worker protocol method n)))
                       nil (loop for n in arities maximize n))))

(defun install-protocol (qualified methods doc method-metadata metadata-p source interface-p)
  (let* ((namespace (definition-namespace qualified))
         (local (subseq qualified (1+ (length namespace))))
         (descriptors nil))
    (unless (and (descriptor-list-p methods) (or (null doc) (stringp doc))
                 (or (null source) (map-value-p source))
                 (descriptor-list-p method-metadata)
                 (every (lambda (pair) (and (consp pair) (local-name-p (car pair))
                                            (map-value-p (cdr pair))
                                            (let ((doc (value-get (cdr pair) (keyword-value "doc"))))
                                              (or (null doc) (stringp doc))))) method-metadata))
      (raise-clj :compile "Malformed protocol declaration for ~A" qualified))
    (dolist (declaration methods)
      (unless (and (descriptor-list-p declaration) (local-name-p (car declaration))
                   (cdr declaration)
                   (every (lambda (n) (typep n '(integer 1 20))) (cdr declaration)))
        (raise-clj :compile "Invalid method declaration in protocol ~A" qualified))
      (validate-unique-items (cdr declaration) #'eql "method arities")
      (let ((meta (cdr (assoc (car declaration) method-metadata :test #'equal))))
        (unless (or interface-p meta) (raise-clj :compile "Missing protocol method metadata for ~A" (car declaration)))
        (push (make-protocol-method :name (car declaration) :arities (copy-list (cdr declaration))
                                    :doc (and meta (value-get meta (keyword-value "doc"))))
              descriptors)))
    (validate-unique-items (mapcar #'protocol-method-name descriptors) #'equal "protocol method names")
    (let* ((previous (protocol-owner qualified))
           (protocol (make-clj-protocol :name qualified :doc doc :methods descriptors :metadata-p metadata-p
                                        :extensions (when previous (clj-protocol-extensions previous)))))
      (let* ((name (generated-class-name qualified)) (interface (make-protocol-interface :name name)))
        (setf (clj-protocol-interface protocol) interface
              (gethash name *generated-class-names*) interface)
        (when interface-p
          (setf (protocol-interface-owner interface) protocol)
          (define-var qualified source interface)
          (return-from install-protocol interface)))
      (define-var qualified (if doc (assoc-pair source (keyword-value "doc") doc) source) protocol)
      (dolist (method descriptors)
        (let ((name (protocol-method-name method)))
          (define-var (qualified-name namespace name) (cdr (assoc name method-metadata :test #'equal))
                      (protocol-dispatcher protocol method))))
      (%name :symbol local))))

(defun type-field (receiver field-name)
  (let* ((type (gethash (class-of receiver) *concrete-types*))
         (slot (and type (cdr (assoc field-name (concrete-type-fields type) :test #'equal)))))
    (unless slot (raise-clj :type "Unknown type field ~A" field-name))
    (slot-value receiver slot)))

(defun field-input (type name value)
  (let ((hint (cdr (assoc name (concrete-type-hints type) :test #'equal))))
    (cond ((equal hint "long") (checked-fixed-integer value -9223372036854775808 9223372036854775807 t))
          ((equal hint "double") (number-double-value (checked-number value)))
          (t value))))

(defun construct-type (class type args &optional factory)
  (let ((fields (concrete-type-fields type)))
    (unless (or (= (length args) (length fields))
                (and (not factory) (eq :record (concrete-type-kind type))
                     (= (length args) (+ 2 (length fields)))))
      (raise-clj :arity "Expected ~D constructor argument~:P, got ~D" (length fields) (length args)))
    (let ((object (make-instance class)))
      (loop for pair in fields for value in args do
        (setf (slot-value object (cdr pair)) (field-input type (car pair) value)))
      (when (eq :record (concrete-type-kind type))
        (let ((tail (nthcdr (length fields) args)))
          (unless (every (lambda (item) (or (null item) (map-value-p item))) tail)
            (raise-clj :type "Record metadata and extension keys require maps or nil"))
          (setf (object-meta object) (first tail) (record-extensions object) (second tail))))
      (when (member *invocation-interface* (concrete-type-owners type))
        (let ((method (find-protocol-method *invocation-interface* "invoke")))
          (miricl-mop:set-funcallable-instance-function object
            (lambda (&rest supplied)
              ;; The last JVM overload receives twenty positional arguments and
              ;; one Object[] containing the remaining arguments.
              (let ((arguments
                      (if (nthcdr 20 supplied)
                          (append (subseq supplied 0 20) (list (coerce (nthcdr 20 supplied) 'vector)))
                          supplied)))
                (dispatch-protocol *invocation-interface* method (cons object arguments)))))))
      object)))

(defun type-implementations (name owners signatures functions)
  ;; EXTEND copies the protocol but shares its method descriptors. A fresh
  ;; DEFPROTOCOL creates new descriptors even for identically named methods.
  (let ((methods nil))
    (loop for signature in signatures for function in functions do
      (unless (and (descriptor-list-p signature) (= 3 (length signature)))
        (raise-clj :compile "Invalid method signature in ~A" name))
      (destructuring-bind (owner operation arity) signature
        (let* ((protocol (cdr (assoc owner owners :test #'equal)))
               (method (and protocol (find-protocol-method protocol operation)))
               (entry (assoc method methods)))
          (unless (and method (member arity (protocol-method-arities method)))
            (raise-clj :compile "Invalid method signature in ~A" name))
          (when (assoc arity (cdr entry))
            (raise-clj :compile "Duplicate implementation of ~A.~A/~D" owner operation arity))
          (unless entry
            (setf entry (list method))
            (push entry methods))
          (push (cons arity function) (cdr entry)))))
    methods))

(defun make-language-class (name kind fields hints mutable owners signatures functions
                            &optional (superclass :object-class))
  (let ()
    (unless (and (descriptor-list-p fields) (every #'local-name-p fields)
                 (descriptor-list-p owners) (every #'stringp owners)
                 (descriptor-list-p signatures) (= (length signatures) (length functions))
                 (every #'functionp functions))
      (raise-clj :compile "Invalid type declaration for ~A" name))
    (validate-unique-items fields #'equal "field names")
    (validate-unique-items owners #'equal "interface names")
    (let* ((protocols (mapcar #'protocol-owner owners))
           (methods (if (member nil protocols)
                        (raise-clj :compile "Invalid interface in ~A" name)
                        (type-implementations name (mapcar #'cons owners protocols) signatures functions)))
           (slots (mapcar (lambda (name) (cons name (make-symbol name))) fields))
           (type (make-concrete-type :fields slots :owners protocols :kind kind :hints hints
                                     :mutable mutable :methods methods :superclass superclass))
           (callable (member *invocation-interface* protocols))
           (base (case kind (:record (find-class 'clj-record)) (:reify (find-class 'clj-reified))))
           (class (miricl-mop:ensure-class name
                    :direct-superclasses (append (when base (list base))
                                          (when callable (list (find-class 'miricl-mop:funcallable-standard-object))))
                    :metaclass (if callable 'miricl-mop:funcallable-standard-class 'standard-class)
                    :direct-slots (mapcar (lambda (pair) (list :name (cdr pair))) slots))))
      ;; GET and keyword invocation also use the shared lookup generics.
      ;; Override their built-in fallback even for an omitted overload.
      (when (member *lookup-interface* protocols)
        (let ((method (find-protocol-method *lookup-interface* "valAt")))
          (dolist (entry (protocol-method-entries method))
            (let ((arity (car entry)))
              (add-receiver-method (cdr entry) class
                (or (direct-method type method arity)
                    (lambda (&rest args) (declare (ignore args))
                      (missing-method *lookup-interface* method arity))))))))
      (initialize-nominal-type type)
      (setf (gethash class *concrete-types*) type)
      (values class type))))

(defun install-language-type (qualified kind fields hints mutable owners signatures source &rest functions)
  (unless (or (null source) (map-value-p source)) (raise-clj :compile "Invalid type metadata"))
  (let* ((namespace (definition-namespace qualified)) (local (subseq qualified (1+ (length namespace)))))
    (multiple-value-bind (class type)
        (make-language-class (make-symbol qualified) kind fields hints mutable owners signatures functions)
      (when (eq kind :record)
        (define-var (qualified-name namespace (concatenate 'string "map->" local)) source
          (lambda (&rest args)
            (unless (= 1 (length args)) (raise-clj :arity "A map factory takes one argument"))
            (record-from-map class type (first args)))))
      (define-var (qualified-name namespace (concatenate 'string "->" local)) source
                  (lambda (&rest args) (construct-type class type args t)))
      (define-var qualified source class)
      (setf (gethash (generated-class-name qualified) *generated-class-names*) class)
      class)))

(defun record-fields (value)
  (concrete-type-fields (gethash (class-of value) *concrete-types*)))

(defun record-key-slot (value key)
  (when (and (named-value-p key) (eq (named-value-kind key) :keyword) (null (named-value-separator key)))
    (cdr (assoc (named-value-text key) (record-fields value) :test #'equal))))

(defun record-lookup (value key)
  (let ((slot (record-key-slot value key)))
    (if slot (values (slot-value value slot) t key)
        (value-lookup (record-extensions value) key))))

(defun record-seq (value)
  (labels ((entries (fields)
             (if fields
                 (let ((field (first fields)))
                   (sequence-node (lambda () (entry-value (keyword-value (car field)) (slot-value value (cdr field))))
                                  (lambda () (entries (rest fields)))))
                 (seq-value (record-extensions value)))))
    (entries (record-fields value))))

(defun record-map (value)
  (conj-one (%collection :map #()) value))

(defun record-from-map (class type value)
  (let* ((map (if (kindp value :map) value
                  (reduce #'conj-one (data-items value) :initial-value (%collection :map #()))))
         (args (loop for (name) in (concrete-type-fields type)
                     for key = (keyword-value name)
                     for value = (value-get map key)
                     for hint = (cdr (assoc name (concrete-type-hints type) :test #'equal))
                     do (when (or (and (equal hint "long") (not (typep value '(signed-byte 64))))
                                  (and (equal hint "double") (not (typep value 'double-float))))
                          (raise-clj :type "Map factory requires a ~A value for field ~A" hint name))
                        (setf map (without-key map key :map))
                     collect value)))
    (construct-type class type (append args (list nil (and (plusp (value-count map)) map))))))

(defun copy-object-with-meta (value meta)
  (let* ((class (class-of value)) (type (gethash class *concrete-types*))
         (args (loop for pair in (concrete-type-fields type) collect (slot-value value (cdr pair))))
         (copy (construct-type class type args)))
    (if (record-value-p value) (setf (record-extensions copy) (record-extensions value))
        (setf (reified-workers copy) (reified-workers value)))
    (setf (object-meta copy) meta)
    copy))

(defun record-assoc (value key element)
  (let ((slot (record-key-slot value key)) (copy (copy-object-with-meta value (object-meta value))))
    (if slot (setf (slot-value copy slot) (field-input (gethash (class-of value) *concrete-types*)
                                                       (named-value-text key) element))
        (setf (record-extensions copy) (assoc-pair (record-extensions value) key element)))
    copy))

(defun record-dissoc (value key)
  (if (record-key-slot value key)
      (with-value-meta (without-key (record-map value) key :map) (object-meta value))
      (let ((copy (copy-object-with-meta value (object-meta value)))
            (extensions (dissoc-key (record-extensions value) key)))
        (setf (record-extensions copy) (and (plusp (value-count extensions)) extensions))
        copy)))

(defun struct-template (basis)
  (unless (struct-definition-p basis) (raise-clj :type "Expected a definition from create-struct"))
  (struct-definition-template basis))

(defcore "create-struct" (0 nil) (&rest keys)
  (unless keys (raise-clj :argument "create-struct requires at least one key"))
  (let ((pairs (loop for key in keys append (list key nil))))
    (%struct-definition (collection-storage (array-map-from-even-pairs pairs (length pairs) t)))))

(defcore "struct" (1 nil) (basis &rest values)
  (let ((template (struct-template basis)))
    (when (> (length values) (ash (length template) -1))
      (raise-clj :argument "Too many values for the declared struct keys"))
    (let ((pairs (if values (copy-seq template) template)))
      (loop for value in values for i from 1 by 2 do (setf (svref pairs i) value))
      (%struct-map pairs basis))))

(defcore "struct-map" (1 nil) (basis &rest inits)
  (let ((map (%struct-map (struct-template basis) basis)))
    (when (oddp (length inits))
      (raise-clj :argument "Missing value for struct key ~A" (pr-value (car (last inits)))))
    (if inits (apply #'value-assoc map inits) map)))

(defcore "accessor" (2 2) (basis key)
  (let* ((template (struct-template basis)) (i (persistent-array-index template key)))
    (unless i (raise-clj :argument "Undeclared struct key ~A" (pr-value key)))
    (%struct-accessor basis (1+ i))))

(flet ((describe-struct (name args doc)
         (install-extension (qualified-name "clojure.core" name) args doc (core-function name))))
  (describe-struct "create-struct" '((& keys)) "Define an ordered set of fixed keys for struct and struct-map.")
  (describe-struct "struct" '((s & vals)) "Fill the keys of s in order. Missing values default to nil.")
  (describe-struct "struct-map" '((s & inits)) "Create a struct from key/value pairs. Extra keys are allowed.")
  (describe-struct "accessor" '((s key)) "Return a lookup function for a declared key of structs made with s."))

(defcore "satisfies?" (2 2) (protocol receiver)
  (unless (clj-protocol-p protocol) (raise-clj :type "satisfies? requires a protocol"))
  (clj-bool (or (implements-protocol-p receiver protocol) (external-extension protocol receiver))))

(defcore "instance?" (2 2) (class receiver)
  (clj-bool
   (cond ((language-class-p class)
          (and (not (clj-nil-p receiver)) (nominal-subclass-p (language-class receiver) class)))
         ((foreign-function-p class) (foreign-instance-p class receiver))
         (t (raise-clj :type "instance? requires a class or interface")))))

(defun write-type-field (value name input)
  (let ((type (gethash (class-of value) *concrete-types*)))
    (unless (and type (member name (concrete-type-mutable type) :test #'equal))
      (raise-clj :type "Field ~A is immutable" name))
    (setf (slot-value value (cdr (assoc name (concrete-type-fields type) :test #'equal)))
          (field-input type name input))))

(defun object-string-method-p (value)
  (direct-method (receiver-type value)
                 (find-protocol-method *object-methods* "toString") 1))

(defun reified-method-worker (index)
  (lambda (receiver &rest args)
    (apply (nth index (reified-workers (method-object receiver))) receiver args)))

(defvar *reified-classes* (make-hash-table :test 'eq))

(defun make-reified-object (site owners signatures meta parent &rest workers)
  ;; A source occurrence retains its class across evaluations. Each value carries
  ;; its own closures, including a with-meta copy created after the lexical call.
  (unless (or (null parent) (typep parent 'clj-error))
    (raise-clj :compile "Invalid proxy superclass"))
  (let* ((class (gethash site *reified-classes*)) (type (gethash class *concrete-types*))
         (superclass (if parent (language-class parent) :object-class)))
    ;; Rebinding an alias can permute the same set of owners. Worker indices
    ;; follow their source order, so check the corresponding owners in order.
    (unless (and type (eq superclass (concrete-type-superclass type))
                 (= (length owners) (length (concrete-type-owners type)))
                 (every (lambda (owner installed)
                          (let ((current (protocol-owner owner)))
                            (and current (eq (protocol-identity current) (protocol-identity installed)))))
                        owners (concrete-type-owners type)))
      (multiple-value-setq (class type)
        (make-language-class (gensym "REIFY") :reify nil nil nil owners signatures
                             (loop for index below (length workers) collect (reified-method-worker index))
                             superclass))
      (setf (gethash site *reified-classes*) class))
    (let ((object (construct-type class type nil)))
      (setf (reified-workers object) workers (object-meta object) meta)
      (if parent (progn (setf (clj-error-proxy parent) object) parent) object))))

(defparameter *builtin-type-names*
  ;; Only the nominal relationships represented in this guest appear here.
  ;; Each entry lists the printed name, source aliases, class key and direct bases.
  '(("clojure.lang.Object" ("Object" "java.lang.Object") :object-class)
    ("clojure.lang.Throwable" ("Throwable" "java.lang.Throwable") :throwable-class :object-class)
    ("clojure.lang.Exception" ("Exception" "java.lang.Exception") :exception-class :throwable-class)
    ("clojure.lang.RuntimeException" ("RuntimeException" "java.lang.RuntimeException") :runtime-exception-class :exception-class)
    ("clojure.lang.ExecutionException" ("java.util.concurrent.ExecutionException") :execution-class :exception-class)
    ("clojure.lang.CancellationException" ("java.util.concurrent.CancellationException") :cancellation-class :runtime-exception-class)
    ("clojure.lang.InterruptedException" ("InterruptedException" "java.lang.InterruptedException") :interrupted-class :exception-class)
    ("clojure.lang.ExceptionInfo" nil :ex-info-class :runtime-exception-class)
    ("clojure.lang.Error" ("Error" "java.lang.Error") :error-class :throwable-class)
    ("clojure.lang.AssertionError" ("AssertionError" "java.lang.AssertionError") :assertion-class :error-class)
    ("clojure.lang.LinkageError" ("LinkageError" "java.lang.LinkageError") :linkage-error-class :error-class)
    ("clojure.lang.IncompatibleClassChangeError" ("IncompatibleClassChangeError" "java.lang.IncompatibleClassChangeError") :class-change-error-class :linkage-error-class)
    ("clojure.lang.IllegalAccessError" ("IllegalAccessError" "java.lang.IllegalAccessError") :illegal-access-error-class :class-change-error-class)
    ("clojure.lang.Class" ("Class" "java.lang.Class") :class-class :object-class)
    ("clojure.lang.Boolean/TYPE" ("Boolean/TYPE" "java.lang.Boolean/TYPE") :primitive-boolean)
    ("clojure.lang.Character/TYPE" ("Character/TYPE" "java.lang.Character/TYPE") :primitive-char)
    ("clojure.lang.Byte/TYPE" ("Byte/TYPE" "java.lang.Byte/TYPE") :primitive-byte)
    ("clojure.lang.Short/TYPE" ("Short/TYPE" "java.lang.Short/TYPE") :primitive-short)
    ("clojure.lang.Integer/TYPE" ("Integer/TYPE" "java.lang.Integer/TYPE") :primitive-int)
    ("clojure.lang.Long/TYPE" ("Long/TYPE" "java.lang.Long/TYPE") :primitive-long)
    ("clojure.lang.Float/TYPE" ("Float/TYPE" "java.lang.Float/TYPE") :primitive-float)
    ("clojure.lang.Double/TYPE" ("Double/TYPE" "java.lang.Double/TYPE") :primitive-double)
    ("clojure.lang.Comparator" ("java.util.Comparator") :comparator-interface)
    ("clojure.lang.Closeable" ("java.io.Closeable") :closeable-interface)
    ("clojure.lang.Comparable" ("Comparable" "java.lang.Comparable") :comparable-interface)
    ("clojure.lang.String" ("String" "java.lang.String") :string-class :object-class :comparable-interface)
    ("clojure.lang.Boolean" ("Boolean" "java.lang.Boolean") :boolean-class :object-class :comparable-interface)
    ("clojure.lang.Character" ("Character" "java.lang.Character") :character-class :object-class :comparable-interface)
    ("clojure.lang.Number" ("Number" "java.lang.Number") :number-class :object-class)
    ("clojure.lang.Long" ("Long" "java.lang.Long") :long-class :number-class :comparable-interface)
    ("clojure.lang.Double" ("Double" "java.lang.Double") :double-class :number-class :comparable-interface)
    ("clojure.lang.BigDecimal" ("java.math.BigDecimal") :decimal-class :number-class :comparable-interface)
    ("clojure.lang.UUID" ("java.util.UUID") :uuid-class :object-class :comparable-interface)
    ("clojure.lang.Instant" ("java.util.Date") :instant-class :object-class :comparable-interface)
    ("clojure.lang.BigInt" nil :bigint-class :number-class)
    ("clojure.lang.Ratio" nil :ratio-class :number-class :comparable-interface)
    ("clojure.lang.IFn" nil :ifn-interface)
    ("clojure.lang.ILookup" nil :lookup-interface)
    ("clojure.lang.IEditableCollection" nil :editable-interface)
    ("clojure.lang.ITransientCollection" nil :transient-interface)
    ("clojure.lang.ITransientAssociative" nil :transient-associative-interface :transient-interface :lookup-interface)
    ("clojure.lang.ITransientAssociative2" nil :transient-associative2-interface :transient-associative-interface)
    ("clojure.lang.ITransientMap" nil :transient-map-interface :transient-associative-interface)
    ("clojure.lang.ITransientVector" nil :transient-vector-interface :transient-associative-interface :indexed-interface)
    ("clojure.lang.ITransientSet" nil :transient-set-interface :transient-interface)
    ("clojure.lang.IDeref" nil :deref-interface)
    ("clojure.lang.IBlockingDeref" nil :blocking-deref-interface)
    ("clojure.lang.IPending" nil :pending-interface)
    ("clojure.lang.Counted" nil :counted-interface)
    ("clojure.lang.Indexed" nil :indexed-interface :counted-interface)
    ("clojure.lang.Future" ("java.util.concurrent.Future") :future-interface)
    ("clojure.lang.Seqable" nil :seqable-interface)
    ("clojure.lang.Reversible" nil :reversible-interface)
    ("clojure.lang.IKVReduce" nil :kv-reduce-interface)
    ("clojure.lang.IReduceInit" nil :reduce-init-interface)
    ("clojure.lang.IPersistentCollection" nil :collection-interface :seqable-interface)
    ("clojure.lang.Associative" nil :associative-interface :collection-interface :lookup-interface)
    ("clojure.lang.IPersistentVector" nil :vector-interface :associative-interface :reversible-interface :indexed-interface)
    ("clojure.lang.IPersistentMap" nil :map-interface :associative-interface :counted-interface)
    ("clojure.lang.IPersistentSet" nil :set-interface :collection-interface :counted-interface)
    ("clojure.lang.IRecord" nil :record-interface)
    ("clojure.lang.ISeq" nil :seq-interface :collection-interface)
    ("clojure.lang.Keyword" nil :keyword-class :object-class :ifn-interface :comparable-interface)
    ("clojure.lang.Symbol" nil :symbol-class :object-class :ifn-interface :comparable-interface)
    ("clojure.lang.PersistentVector" nil :vector-class :object-class :vector-interface :ifn-interface :comparable-interface :editable-interface :kv-reduce-interface)
    ("clojure.core.Vec" nil :primitive-vector-class :object-class :vector-interface :ifn-interface :comparable-interface :kv-reduce-interface)
    ("clojure.lang.APersistentVector$SubVector" nil :subvector-class :object-class :vector-interface :ifn-interface :comparable-interface :kv-reduce-interface)
    ("clojure.lang.PersistentVector$TransientVector" nil :transient-vector-class :object-class :transient-vector-interface :transient-associative2-interface :ifn-interface)
    ("clojure.lang.PersistentArrayMap$TransientArrayMap" nil :transient-array-map-class :object-class :transient-map-interface :transient-associative2-interface :ifn-interface)
    ("clojure.lang.PersistentHashMap$TransientHashMap" nil :transient-hash-map-class :object-class :transient-map-interface :transient-associative2-interface :ifn-interface)
    ("clojure.lang.PersistentHashSet$TransientHashSet" nil :transient-set-class :object-class :transient-set-interface :ifn-interface)
    ("clojure.lang.MapEntry" nil :entry-class :object-class :vector-interface :ifn-interface :comparable-interface)
    ("clojure.lang.PersistentArrayMap" nil :array-map-class :object-class :map-interface :ifn-interface :editable-interface :kv-reduce-interface)
    ("clojure.lang.PersistentStructMap" nil :struct-map-class :object-class :map-interface :ifn-interface)
    ("clojure.lang.PersistentHashMap" nil :hash-map-class :object-class :map-interface :ifn-interface :editable-interface :kv-reduce-interface)
    ("clojure.lang.PersistentTreeMap" nil :tree-map-class :object-class :map-interface :ifn-interface :reversible-interface :kv-reduce-interface)
    ("clojure.lang.APersistentSet" nil :set-class :object-class :set-interface :ifn-interface)
    ("clojure.lang.PersistentHashSet" nil :hash-set-class :set-class :editable-interface)
    ("clojure.lang.PersistentTreeSet" nil :tree-set-class :set-class :reversible-interface)
    ("clojure.lang.PersistentQueue" nil :queue-class :object-class :seq-interface :counted-interface)
    ("clojure.lang.PersistentList" nil :list-class :object-class :seq-interface :counted-interface)
    ("clojure.lang.LazySeq" nil :lazy-class :object-class :seq-interface :pending-interface)
    ("clojure.lang.Seq" nil :sequence-class :object-class :seq-interface)
    ("clojure.lang.Function" nil :function-class :object-class :ifn-interface :comparator-interface)
    ("clojure.lang.MultiFn" nil :multifn-class :object-class :ifn-interface)
    ("clojure.lang.Var" nil :var-class :object-class :ifn-interface :deref-interface)
    ("clojure.lang.Ref" nil :ref-class :object-class :deref-interface :ifn-interface)
    ("clojure.lang.Agent" nil :agent-class :object-class :deref-interface)
    ("clojure.lang.Delay" nil :delay-class :object-class :deref-interface :pending-interface)
    ("clojure.lang.Promise" nil :promise-class :object-class :deref-interface :blocking-deref-interface :pending-interface :ifn-interface)
    ("clojure.lang.FutureTask" nil :future-class :object-class :deref-interface :blocking-deref-interface :pending-interface :future-interface)
    ("clojure.lang.Atom" nil :atom-class :object-class :deref-interface)))

(defun collect-nominal-supers (bases bases-of)
  (loop with pending = (copy-list bases) with seen = nil
        while pending for item = (pop pending)
        unless (member item seen) do
          (push item seen) (setf pending (append (funcall bases-of item) pending))
        finally (return seen)))

(defparameter *builtin-type-index*
  ;; Build both indexes before publication. Each class key maps to the
  ;; original row paired with its proper ancestors, including interfaces.
  (let ((classes (make-hash-table :test 'eq)) (names (make-hash-table :test 'equal)))
    (dolist (entry *builtin-type-names*)
      (setf (gethash (third entry) classes) (list entry)
            (gethash (first entry) names) entry)
      (dolist (alias (second entry)) (setf (gethash alias names) entry)))
    (flet ((bases (class) (cdddr (car (gethash class classes)))))
      (dolist (entry *builtin-type-names*)
        (setf (cdr (gethash (third entry) classes)) (collect-nominal-supers (cdddr entry) #'bases))))
    (cons classes names)))

(defun builtin-type-entry (name)
  (and (stringp name) (values (gethash name (cdr *builtin-type-index*)))))

(defun builtin-class-entry (value)
  (and (keywordp value) (car (gethash value (car *builtin-type-index*)))))

(defun builtin-class-key (name)
  (third (builtin-type-entry name)))

(defun builtin-instance-p (class value)
  (and (not (clj-nil-p value)) (nominal-subclass-p (language-class value) class)))

(defun external-extension (protocol value)
  (let ((extensions (clj-protocol-extensions protocol)))
    (when extensions
      (if (clj-nil-p value) (assoc nil extensions)
          (let ((class (language-class value)))
            (or (assoc class extensions)
                (loop for parent = (nominal-superclass class) then (nominal-superclass parent)
                      while (and parent (not (eq parent :object-class)))
                      for entry = (assoc parent extensions) when entry return entry)
                (loop with best = nil for entry in extensions for target = (car entry)
                      when (and target (not (eq target :object-class)) (nominal-subclass-p class target)
                                (or (null best) (nominal-subclass-p target (car best))))
                        do (setf best entry)
                      finally (return best))
                (assoc :object-class extensions)))))))

(defun checked-protocol (protocol)
  (unless (and (clj-protocol-p protocol) (find #\/ (clj-protocol-name protocol)))
    (raise-clj :type "Expected a Clojure protocol"))
  protocol)

(install-var "miriclj.internal" "protocol-implementation"
  (lambda (protocol receiver)
    (checked-protocol protocol)
    (if (implements-protocol-p receiver protocol) receiver
        (cdr (external-extension protocol receiver)))))

(defun extend-language-type (target &rest pairs)
  (unless (and (evenp (length pairs))
               (or (null target) (language-class-p target)))
    (raise-clj :type "extend requires a type or nil and protocol/method map pairs"))
  (let ((updates nil) (type (gethash target *concrete-types*)))
    (loop for (protocol methods) on pairs by #'cddr do
      (checked-protocol protocol)
      (when (directly-implements-p type protocol)
        (raise-clj :protocol "Type already directly implements ~A" (clj-protocol-name protocol)))
      (unless (map-value-p methods) (raise-clj :type "Expected a protocol method map"))
      (loop for entry in (data-items methods) for key = (entry-part entry 0) for fn = (entry-part entry 1)
            unless (and (named-value-p key) (eq :keyword (named-value-kind key))
                        (find-protocol-method protocol (named-value-text key))
                        (truthy-p (funcall (core-function "ifn?") fn)))
              do (raise-clj :protocol "Invalid protocol method or implementation"))
      ;; Dispatch and find-protocol-impl share the validated persistent
      ;; map. A retained protocol still sees its original extensions.
      (push (cons protocol methods) updates))
    (dolist (update (nreverse updates))
      (let* ((qualified (clj-protocol-name (car update)))
             (protocol (copy-clj-protocol (checked-protocol (protocol-owner qualified))))
             (extensions (clj-protocol-extensions protocol)))
        (setf (clj-protocol-extensions protocol)
              (acons target (cdr update) (remove target extensions :key #'car)))
        ;; Captured functions retain the extension table from their definition.
        ;; Calls through the method Var observe the replacement immediately.
        (install-qualified-var qualified protocol)
        (dolist (method (clj-protocol-methods protocol))
          (install-var (definition-namespace qualified) (protocol-method-name method)
                       (protocol-dispatcher protocol method))))))
  nil)

(defcore-forward "extend" (1 nil) extend-language-type)
(defcore "extends?" (2 2) (protocol type)
  (checked-protocol protocol)
  (let ((concrete (gethash type *concrete-types*)))
    (clj-bool (or (directly-implements-p concrete protocol)
                  (assoc type (clj-protocol-extensions protocol))))))
(defcore "extenders" (1 1) (protocol)
  (let ((entries (clj-protocol-extensions (checked-protocol protocol))))
    (when entries (make-data :list (mapcar #'car entries)))))
