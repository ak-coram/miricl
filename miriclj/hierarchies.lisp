;;;; Nominal type relationships, persistent derivation graphs and multimethods.
(in-package :miriclj)

(defun lookup-generated-class (name)
  (or (gethash name *generated-class-names*) (raise-clj :resolution "Unknown class ~A" name)))

(defun language-class-p (value)
  (or (builtin-class-entry value) (protocol-interface-p value) (typep value 'class)))

(defun language-class-name (value)
  (let ((entry (builtin-class-entry value)))
    (cond (entry (first entry))
          ((protocol-interface-p value) (protocol-interface-name value))
          ((gethash value *concrete-types*)
           (generated-class-name (symbol-name (class-name value)))))))

(defun language-class (value)
  (cond ((clj-nil-p value) nil)
        ((clj-object-p value) :object-class)
        ((and (typep value 'clj-error) (clj-error-proxy value)) (class-of (clj-error-proxy value)))
        ((typep value 'clj-error)
         (case (clj-error-category value)
           (:transient-access :illegal-access-error-class)
           (:ex-info :ex-info-class) (:assertion :assertion-class) (:exception :exception-class)
           (:execution :execution-class) (:cancellation :cancellation-class) (:interrupted :interrupted-class)
           (t :runtime-exception-class)))
        ((language-class-p value) :class-class)
        ((or (eq value t) (eq value :false)) :boolean-class)
        ((integerp value) :long-class)
        ((floatp value) :double-class)
        ((typep value 'ratio) :ratio-class)
        ((clj-bigint-p value) :bigint-class)
        ((clj-decimal-p value) :decimal-class)
        ((clj-uuid-p value) :uuid-class)
        ((clj-instant-p value) :instant-class)
        ((characterp value) :character-class)
        ((stringp value) :string-class)
        ((named-value-p value) (if (eq (named-value-kind value) :keyword) :keyword-class :symbol-class))
        ((collection-p value)
         (case (collection-kind value)
           (:set (if (sorted-storage-p (collection-storage value)) :tree-set-class :hash-set-class))
           (:map (let ((storage (collection-storage value)))
                   (cond ((struct-map-p value) :struct-map-class)
                         ((simple-vector-p storage) :array-map-class)
                         ((sorted-storage-p storage) :tree-map-class) (t :hash-map-class))))
           (:vector (cond ((map-entry-p value) :entry-class) ((subvector-p value) :subvector-class)
                          ((primitive-vector-p (collection-storage value)) :primitive-vector-class)
                          (t :vector-class)))
           (:list :list-class)
           (:queue :queue-class)
           (:seq (if (deferred-sequence-p (collection-storage value)) :lazy-class :sequence-class))))
        ((clj-transient-p value)
         (ecase (clj-transient-kind value)
           (:map (if (clj-transient-used value) :transient-array-map-class :transient-hash-map-class))
           (:set :transient-set-class)
           (:vector :transient-vector-class)))
        ((clj-multifn-p value) :multifn-class)
        ((clj-atom-p value) :atom-class)
        ((clj-ref-p value) :ref-class)
        ((clj-agent-p value) :agent-class)
        ((clj-delay-p value) :delay-class)
        ((clj-promise-p value) :promise-class)
        ((clj-future-p value) :future-class)
        ((clj-var-p value) :var-class)
        ((gethash (class-of value) *concrete-types*) (class-of value))
        ((or (clj-function-p value) (functionp value) (struct-accessor-p value) (foreign-function-p value))
         :function-class)
        (t (class-of value))))

(defun nominal-bases (class)
  (if (keywordp class) (cdddr (builtin-class-entry class))
      (let ((type (gethash class *concrete-types*)))
        (cond (type (concrete-type-bases type))
              ((typep class 'class) '(:object-class))))))

(defun initialize-nominal-type (type)
  ;; A generated class captures the declared interface identities. Only
  ;; a superclass outside the built-in graph needs a live registry walk.
  (let* ((superclass (concrete-type-superclass type))
         (interfaces (loop for owner in (concrete-type-owners type)
                           for base = (or (clj-protocol-interface owner)
                                          (builtin-class-key (clj-protocol-name owner)))
                           when (and base (not (eq base :object-class))) collect base))
         (bases (remove-duplicates
                  (cons superclass (if (eq (concrete-type-kind type) :record)
                                       (list* :record-interface :map-interface interfaces)
                                       interfaces)))))
    (setf (concrete-type-bases type) bases)
    (when (builtin-class-entry superclass)
      (setf (concrete-type-supers type) (collect-nominal-supers bases #'nominal-bases)))))

(defun nominal-superclass (class)
  ;; Interface base lists contain only interfaces. A concrete class's first
  ;; base is its superclass, whose own superclass chain reaches Object.
  (let ((base (first (nominal-bases class))))
    (and base (or (eq base :object-class) (nominal-superclass base)) base)))

(defun nominal-supers (class)
  (if (keywordp class) (cdr (gethash class (car *builtin-type-index*)))
      (let ((type (gethash class *concrete-types*)))
        (cond (type (or (concrete-type-supers type)
                        (collect-nominal-supers (concrete-type-bases type) #'nominal-bases)))
              ((typep class 'class) '(:object-class))))))

(defun nominal-subclass-p (child parent)
  (and child (or (eq child parent) (eq parent :object-class) (member parent (nominal-supers child)))))

(defcore-forward "class" (1 1) language-class)
(defcore "class?" (1 1) (value) (clj-bool (language-class-p value)))
(defcore "type" (1 1) (value)
  (let ((type (value-lookup (value-meta value) (keyword-value "type"))))
    (if (truthy-p type) type (language-class value))))

(defun hierarchy-map (parents ancestors descendants)
  (make-data :map (list (keyword-value "parents") parents (keyword-value "ancestors") ancestors
                        (keyword-value "descendants") descendants)))

(defun empty-hierarchy ()
  (let ((map (make-data :map nil))) (hierarchy-map map map map)))

(defcore-forward "make-hierarchy" (0 0) empty-hierarchy)

(defun global-hierarchy () (read-var-key 'miriclj.user::|clojure.core/global-hierarchy|))

(defun hierarchy-field (hierarchy key)
  (value-lookup hierarchy (keyword-value key)))

(defun require-hierarchy (hierarchy)
  (unless (and (kindp hierarchy :map)
               (every (lambda (key) (kindp (hierarchy-field hierarchy key) :map))
                      '("parents" "ancestors" "descendants")))
    (raise-clj :type "Expected a hierarchy with parents, ancestors and descendants maps"))
  hierarchy)

(defun set-has-value (set item) (nth-value 1 (value-lookup set item)))

(defun collect-relatives (hierarchy tag key)
  (let* ((relations (hierarchy-field hierarchy key))
         (result (value-lookup relations tag)))
    (when (language-class-p tag)
      (cond ((equal key "descendants") (raise-clj :argument "Cannot get descendants of classes"))
            (t (let* ((indirect (equal key "ancestors"))
                      (bases (if indirect (nominal-supers tag) (nominal-bases tag))))
                 (loop for base in bases do
                   (setf result (conj-one (or result (make-data :set nil)) base))
                   (when indirect
                     (dolist (item (data-items (value-lookup relations base)))
                       (setf result (conj-one result item)))))))))
    (and (plusp (value-count result)) result)))

(defmacro define-relative-query (name)
  `(defcore ,name (1 2) (first &optional (second nil explicit))
     (if explicit (collect-relatives first second ,name)
         (collect-relatives (global-hierarchy) first ,name))))

(define-relative-query "ancestors")
(define-relative-query "descendants")
(define-relative-query "parents")

(defun hierarchy-isa (hierarchy child parent)
  (or (value-equal child parent)
      (and (language-class-p parent) (language-class-p child) (nominal-subclass-p child parent))
      (set-has-value (collect-relatives hierarchy child "ancestors") parent)
      (and (kindp parent :vector) (kindp child :vector) (= (value-count parent) (value-count child))
           (loop for i below (value-count parent)
                 always (hierarchy-isa hierarchy (value-lookup child i) (value-lookup parent i))))))

(defcore "isa?" (2 3) (a b &optional (c nil explicit))
  (clj-bool (if explicit (hierarchy-isa a b c) (hierarchy-isa (global-hierarchy) a b))))

(defun add-relations (table keys items)
  ;; Adding one edge gives the child's descendants all ancestors of the parent,
  ;; and symmetrically gives the parent's ancestors all descendants of the child.
  (dolist (key keys table)
    (let ((set (or (value-lookup table key) (make-data :set nil))))
      (setf table (assoc-pair table key (reduce #'conj-one items :initial-value set))))))

(defun extend-hierarchy (hierarchy tag parent)
  (let* ((parents (hierarchy-field hierarchy "parents"))
         (ancestors (hierarchy-field hierarchy "ancestors"))
         (descendants (hierarchy-field hierarchy "descendants"))
         (above (cons parent (data-items (value-lookup ancestors parent))))
         (below (cons tag (data-items (value-lookup descendants tag)))))
    (hierarchy-map (add-relations parents (list tag) (list parent))
                   (add-relations ancestors below above) (add-relations descendants above below))))

(defun derive-tag (hierarchy tag parent)
  (require-hierarchy hierarchy)
  (unless (and (or (language-class-p tag) (named-value-p tag)) (named-value-p parent))
    (raise-clj :type "derive requires a named parent and a class or named child"))
  (when (value-equal tag parent) (raise-clj :argument "Cannot derive a tag from itself"))
  (cond ((set-has-value (value-lookup (hierarchy-field hierarchy "parents") tag) parent) hierarchy)
        ((set-has-value (value-lookup (hierarchy-field hierarchy "ancestors") tag) parent)
         (raise-clj :argument "~A is already an ancestor of ~A" (pr-value parent) (pr-value tag)))
        ((set-has-value (value-lookup (hierarchy-field hierarchy "ancestors") parent) tag)
         (raise-clj :argument "Cyclic derivation of ~A from ~A" (pr-value tag) (pr-value parent)))
        (t (extend-hierarchy hierarchy tag parent))))

(defun underive-tag (hierarchy tag parent)
  (require-hierarchy hierarchy)
  (let ((parents (hierarchy-field hierarchy "parents")))
    (if (set-has-value (value-lookup parents tag) parent)
        (let ((result (empty-hierarchy)) (iterator (unordered-iterator parents)))
          (loop while (funcall iterator :more?) do
            (multiple-value-bind (child bases) (funcall iterator :get)
              (dolist (base (data-items bases))
                (unless (and (value-equal tag child) (value-equal parent base))
                  (setf result (extend-hierarchy result child base))))))
          result)
        hierarchy)))

(defun update-global-hierarchy (function tag parent)
  (let ((var (var-at-key 'miriclj.user::|clojure.core/global-hierarchy|)))
    (with-reference-lock ((clj-var-state var))
      (publish-var-root var (funcall function (clj-var-root var) tag parent))))
  nil)

(defcore "derive" (2 3) (a b &optional (c nil explicit))
  (if explicit (derive-tag a b c)
      (progn
        (unless (and (named-value-p b) (named-value-separator b)
                     (or (language-class-p a) (and (named-value-p a) (named-value-separator a))))
          (raise-clj :argument "Global derive requires namespace-qualified names or a child class"))
        (update-global-hierarchy #'derive-tag a b))))

(defcore "underive" (2 3) (a b &optional (c nil explicit))
  (if explicit (underive-tag a b c) (update-global-hierarchy #'underive-tag a b)))

(defun new-multifn (name dispatch default hierarchy)
  (unless (truthy-p (funcall (core-function "ifn?") dispatch))
    (raise-clj :type "Multimethod dispatch must be callable"))
  (unless (or (clj-atom-p hierarchy) (clj-var-p hierarchy))
    (raise-clj :type "Multimethod hierarchy must be a Var or atom"))
  (make-clj-multifn :name name :dispatch dispatch :default default :hierarchy hierarchy
                    :tables (cons (make-data :map nil) (make-data :map nil))))

(defun require-multifn (multi)
  (unless (clj-multifn-p multi) (raise-clj :type "Expected a multimethod"))
  multi)

(defun multimethod-hierarchy (multi)
  (let ((ref (clj-multifn-hierarchy multi)))
    (if (clj-var-p ref) (var-value ref) (clj-atom-value ref))))

(defun preferred-dispatch-p (preferences hierarchy x y)
  ;; Preferences propagate along parent edges on both sides. Inspect each
  ;; ancestor pair once even for diamonds. Preference edges do not compose.
  (when (plusp (value-count preferences))
    (let ((left (cons x (data-items (collect-relatives hierarchy x "ancestors"))))
          (right (cons y (data-items (collect-relatives hierarchy y "ancestors")))))
      (loop for a in left for preferred = (value-lookup preferences a)
            thereis (and preferred (some (lambda (b) (set-has-value preferred b)) right))))))

(defvar *ancestors-key* (keyword-value "ancestors"))

(defun dispatch-ancestors (hierarchy dispatch)
  ;; After an exact miss symbols and keywords match only through the
  ;; hierarchy. Read the current ancestry once for the whole method walk.
  ;; NIL rules out every candidate. T requests ordinary ISA? for classes,
  ;; vectors, custom comparators and arbitrary user hierarchy maps.
  (macrolet ((unsorted-p (value kind)
               ;; VALUE is a local. Keep this guard beside each read
               ;; without constructing a predicate on every miss.
               `(and (kindp ,value ,kind) (not (sorted-storage-p (collection-storage ,value))))))
    (when (and (named-value-p dispatch) (unsorted-p hierarchy :map))
      (let ((relations (map-get hierarchy *ancestors-key* nil)))
        (when (unsorted-p relations :map)
          (let ((parents (map-get relations dispatch nil)))
            (when (or (null parents) (unsorted-p parents :set))
              (return-from dispatch-ancestors (and parents (plusp (value-count parents)) parents))))))))
  t)

(defun find-derived-method (multi dispatch tables hierarchy)
  (let ((ancestors (dispatch-ancestors hierarchy dispatch))
        (methods (car tables)) (preferences (cdr tables)))
    (or (when ancestors
          (let ((iterator (unordered-iterator methods)) (best nil) (selected nil))
            (flet ((dominates (x y)
                     (or (preferred-dispatch-p preferences hierarchy x y) (hierarchy-isa hierarchy x y))))
              (loop while (funcall iterator :more?) do
                (multiple-value-bind (key method) (funcall iterator :get)
                  (when (if (eq ancestors t) (hierarchy-isa hierarchy dispatch key)
                            (set-has-value ancestors key))
                    (when (or (null selected) (dominates key best)) (setf selected method best key))
                    (unless (dominates best key)
                      (raise-clj :argument "Ambiguous methods ~A and ~A for ~A dispatch value ~A"
                                 (pr-value best) (pr-value key) (clj-multifn-name multi) (pr-value dispatch)))))))
            selected))
        (map-get methods (clj-multifn-default multi) nil))))

(defun find-multimethod (multi dispatch)
  (require-multifn multi)
  (let* ((tables (clj-multifn-tables multi)) (methods (car tables)))
    ;; Key comparisons may run user code. A writer can itself be comparing
    ;; a key and waiting on this reader, so never take its lock. Retry only
    ;; the reference reads until the same tables span the hierarchy read.
    (or (map-get methods dispatch nil)
        (loop for graph = (multimethod-hierarchy multi)
              for current = (clj-multifn-tables multi)
              when (eq tables current)
                return (or (and (not (eq methods (car tables))) (map-get (car tables) dispatch nil))
                           (find-derived-method multi dispatch tables graph))
              do (setf tables current)))))

(defun require-multimethod (multi dispatch)
  (or (find-multimethod multi dispatch)
      (raise-clj :argument "No method in multimethod ~A for dispatch value ~A"
                 (clj-multifn-name multi) (pr-value dispatch))))

(defun invoke-multimethod (multi args)
  (let ((dispatch (apply #'invoke-value (clj-multifn-dispatch multi) args)))
    (apply #'invoke-value (require-multimethod multi dispatch) args)))

(defun publish-methods (multi methods)
  (setf (clj-multifn-tables multi) (cons methods (cdr (clj-multifn-tables multi)))))

(defun add-multimethod (multi key method)
  (require-multifn multi)
  (unless (truthy-p (funcall (core-function "ifn?") method))
    (raise-clj :type "Multimethod method must be callable"))
  (with-reference-lock ((clj-multifn-state multi))
    (publish-methods multi (assoc-pair (car (clj-multifn-tables multi)) key method)))
  multi)

(defcore-forward "get-method" (2 2) find-multimethod)
(defcore "methods" (1 1) (multi) (car (clj-multifn-tables (require-multifn multi))))
(defcore "prefers" (1 1) (multi) (cdr (clj-multifn-tables (require-multifn multi))))

(defcore "prefer-method" (3 3) (multi x y)
  (require-multifn multi)
  (with-reference-lock ((clj-multifn-state multi))
    (let ((prefs (cdr (clj-multifn-tables multi))))
      (when (preferred-dispatch-p prefs (multimethod-hierarchy multi) y x)
        (raise-clj :argument "Preference conflict in multimethod ~A" (clj-multifn-name multi)))
      (let ((updated (add-relations prefs (list x) (list y))))
        (setf (clj-multifn-tables multi) (cons (car (clj-multifn-tables multi)) updated)))))
  multi)

(defcore "remove-method" (2 2) (multi dispatch)
  (require-multifn multi)
  (with-reference-lock ((clj-multifn-state multi))
    (publish-methods multi (without-key (car (clj-multifn-tables multi)) dispatch :map)))
  multi)

(defcore "remove-all-methods" (1 1) (multi)
  (require-multifn multi)
  (with-reference-lock ((clj-multifn-state multi))
    (setf (clj-multifn-tables multi) (cons (make-data :map nil) (make-data :map nil))))
  multi)

(install-var "miriclj.internal" "new-multifn" #'new-multifn)
(install-var "miriclj.internal" "add-method" #'add-multimethod)
