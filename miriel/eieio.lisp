;;;; Generic dispatch and EIEIO using the guest Common Lisp MOP.  Class
;;;; and function names installed in CLOS are private to the bridge.  The
;;;; only callable definitions arriving here are ordinary Elisp closures.
(in-package #:miriel)

(defvar *el-classes* (make-hash-table :test 'eq))
(defvar *el-generics* (make-hash-table :test 'eq))
(defvar *el-structure-classes* (make-hash-table :test 'eq))
(defvar *el-builtin-classes* (make-hash-table :test 'eq))
(defvar *el-next-method* nil)

;; One CLOS argument per independent dispatch criterion. Most methods
;; need only the argument itself. Elisp also has specializers on the
;; head of a cons, the current context and the guest array type.
(defstruct el-method qualifier selectors body description)
(defvar *el-method-arguments* nil)
(defvar *el-loading-generics* nil)

(defun el-class-prototype (class)
  (when class
    (unless (miricl-mop:class-finalized-p class)
      (miricl-mop:finalize-inheritance class))
    (miricl-mop:class-prototype class)))

;; GNU modes can acquire new parents after a method is installed. Keep
;; each mode's specializer independent, then let CLOS combine the methods
;; in the current order returned by derived-mode-all-parents.
(defvar *el-mode-classes* (make-hash-table :test 'equal))

(defun el-mode-class (key)
  (or (gethash key *el-mode-classes*)
      (setf (gethash key *el-mode-classes*)
            (miricl-mop:ensure-class (gensym "MODE")
             :direct-superclasses (if (consp key) key (list (find-class 'standard-object)))))))

(defun el-mode-prototype (mode)
  (when (and (el-symbol-p mode) (el-function-p mode))
    (let ((parents (el-funcall (el-intern "derived-mode-all-parents") (el-check-symbol mode)))
          classes)
      (el-list-length parents)
      (dolist (parent parents)
        (let ((class (gethash (el-check-symbol parent) *el-mode-classes*)))
          (when class (pushnew class classes))))
      (el-class-prototype (if (cdr classes) (el-mode-class (nreverse classes)) (car classes))))))

;; SUBR includes special forms as well as primitive functions. GNU's
;; built-in class descriptors express both branches of the hierarchy.
(defun el-builtin-class (type)
  (el-descriptor-class type (el-intern "built-in-class") *el-builtin-classes* 'standard-object))

(defun el-function-type-p (type)
  (let ((class (el-builtin-class type)))
    (when class
      (let ((parents (miricl-mop:class-precedence-list class)))
        (or (member (gethash (el-intern "function") *el-builtin-classes*) parents)
            (member (gethash (el-intern "subr") *el-builtin-classes*) parents))))))

(defun el-method-selector (type)
  (cond
    ((el-guest-form-p type "eql")
     (el-arity type 1 1)
     (values :eql (miricl-mop:intern-eql-specializer (second type))))
    ((el-guest-form-p type "head")
     (el-arity type 1 1)
     (values :head (miricl-mop:intern-eql-specializer (second type))))
    ((el-guest-form-p type "derived-mode")
     (el-arity type 1 1)
     (values :mode (el-mode-class (el-check-symbol (second type)))))
    ((el-guest-form-p type "subclass")
     (el-arity type 1 1)
     (values :subclass (el-class (el-check-symbol (second type)))))
    ((el-guest-form-p type "eieio--static")
     (el-arity type 1 1)
     (values :static (el-class (el-check-symbol (second type)))))
    (t
     (setq type (el-check-symbol type))
     (let ((builtin (find (el-symbol-name type)
                          '(integer number float symbol null cons list string bool-vector
                            array vector sequence hash-table function)
                          :test #'string-equal :key #'symbol-name)))
       (cond
         ((member builtin '(string vector bool-vector))
          (values :array (miricl-mop:intern-eql-specializer builtin)))
         (builtin (values :class (find-class builtin)))
         ((eq type (el-intern "symbol-with-pos"))
          (values :positioned (find-class 'el-symbol-with-pos)))
         ((gethash type *el-classes*) (values :class (gethash type *el-classes*)))
         ((el-structure-class type) (values :class (el-structure-class type)))
         ((el-oclosure-class type) (values :oclosure (el-oclosure-class type)))
         ((eq type (el-intern "record")) (values :class (find-class 'el-record-instance)))
         ((el-function-type-p type) (values :function (el-builtin-class type)))
         ((and (el-fboundp (el-intern "cl-derived-type-class-p"))
               (el-funcall (el-intern "cl-derived-type-class-p")
                           (el-get type (el-intern "cl--class"))))
          ;; GNU checks that TYPE is usable without arguments and has a
          ;; predicate. Each derived type gets an independent CLOS position
          ;; because an argument can satisfy several unrelated predicates.
          (el-funcall (el-intern "cl--derived-type-generalizers") type)
          (values (cons :derived type) (miricl-mop:intern-eql-specializer t)))
         (t
          (maphash (lambda (key value)
                     (when (eq type value)
                       (return-from el-method-selector (values :class (find-class key)))))
                   *el-struct-types*)
          (el-error "Unknown method specializer ~A" type)))))))

(defun el-selector-value (kind value gf)
  (case kind
    ;; CL-TYPE-OF places positioned symbols under SYMBOL, even for
    ;; positioned nil. Only the class selector needs a non-null symbol.
    (:positioned value)
    (:class (if (el-symbol-with-pos-p value) t value))
    ((:eql :head)
     (when (eq kind :head)
       (setq value (if (consp value) (car value) *el-void*)))
     (if (el-enabled-position-p value) (el-symbol-with-pos-symbol value) value))
    (:mode (el-mode-prototype value))
    (:subclass (when (el-symbol-p value)
                 (el-class-prototype (el-full-class (el-check-symbol value) nil gf))))
    (:static (el-class-prototype (if (el-symbol-p value)
                                    (el-full-class (el-check-symbol value) nil gf)
                                    (el-object-class value nil))))
    (:function
     (when (or (functionp value) (el-special-form-p value))
       (el-class-prototype
        (el-builtin-class (el-check-symbol (el-funcall (el-intern "cl-type-of") value))))))
    (:array (cond ((el-string-p value) 'string)
                  ((bit-vector-p value) 'bool-vector)
                  ((vectorp value) 'vector)))
    (:oclosure
     (when (functionp value)
       (let ((tag (getf (el-lambda-info value) :doc)))
         (when (and tag (symbolp tag)) (el-class-prototype (el-oclosure-class tag))))))))

(defun el-method-function (method primary)
  (let ((body (el-method-body method)) (qualifier (el-method-qualifier method))
        (description (el-method-description method)))
    (lambda (arguments next)
      ;; CLOS selects the chain. Emacs allows replacement arguments that
      ;; would change applicability, so pass them only to the Elisp bodies.
      ;; A private error method must never appear as an Elisp next method.
      (let ((*el-next-method*
              (case qualifier
                (:around (when (next-method-p) #'call-next-method))
                ((nil) (if (and next (not (eq (car next) primary)))
                           (lambda ()
                             (funcall (miricl-mop:method-function (car next)) arguments (cdr next)))
                           description)))))
        (values (apply body *el-method-arguments*))))))

(defun el-method-specializer (key selectors)
  (or (cdr (assoc key selectors))
      ;; EIEIO's static methods apply both to instances and to named
      ;; classes. Compare their ancestry first. The ordinary class or
      ;; subclass position then wins ties at the same specificity.
      (and (eq (cdr key) :static)
           (loop for (selector . spec) in selectors
                 when (and (eql (car key) (car selector))
                           (member (cdr selector) '(:class :subclass))
                           (el-class spec nil))
                   return spec))
      (find-class t)))

(defun el-add-method (gf keys method primary)
  (let ((qualifier (el-method-qualifier method)))
    (add-method gf
      (make-instance 'standard-method
                     :qualifiers (and qualifier (list qualifier))
                     :specializers (loop for key in keys
                                         collect (el-method-specializer key (el-method-selectors method)))
                     :lambda-list (miricl-mop:generic-function-lambda-list gf)
                     :function (el-method-function method primary)))))

(defun el-missing-method (name arguments applicable)
  (let* ((condition (if applicable "cl-no-primary-method" "cl-no-applicable-method"))
         (hook (el-intern condition))
         (record (el-get name (el-intern "cl--generic"))))
    (if (and record (not (eq name hook)) (el-fboundp hook))
        (values (apply #'el-funcall hook record arguments))
        (el-signal condition (cons name arguments)))))

(defun el-add-missing-primary (gf keys name)
  ;; A real default replaces this private method through ADD-METHOD.
  (let ((method (make-instance 'standard-method
                  :qualifiers nil
                  :specializers (make-list (length keys) :initial-element (find-class t))
                  :lambda-list (miricl-mop:generic-function-lambda-list gf)
                  :function (lambda (arguments next)
                              (declare (ignore arguments next))
                              (el-missing-method name *el-method-arguments* nil)))))
    (add-method gf method)
    method))

(defun el-derived-types (source keys)
  (loop for (arg . kind) in keys
        when (and (eql source arg) (consp kind) (eq (car kind) :derived))
          collect (cdr kind)))

(defun el-selector-kinds (source keys)
  ;; Put children ahead of their declared parents independently of the
  ;; order of method installation. Keep the GNU priority relative to HEAD,
  ;; oclosures and ordinary types within this argument or context.
  (let ((types (el-derived-types source keys)))
    (when (cdr types)
      (let* ((parents (loop for type in types
                            collect (el-funcall (el-intern "cl--class-allparents")
                                                (el-get type (el-intern "cl--class")))))
             (order (el-funcall (el-intern "merge-ordered-lists") parents)))
        (el-list-length order)
        (setq types (stable-sort types #'< :key
                      (lambda (type)
                        (or (position type order) (el-error "Missing derived type ~A" type)))))))
    (append '(:eql :mode :head :static :subclass :oclosure)
            (loop for type in types collect (cons :derived type))
            '(:function :array :positioned :class :extra))))

(defun el-order-keys (keys order predicate)
  (stable-sort (copy-list keys) predicate
               :key (lambda (key) (or (position (car key) order) (length order)))))

(defun el-default-primary-p (method)
  (not (or (el-method-qualifier method) (el-method-selectors method))))

(defun el-rebuild-generic (generic methods keys order)
  ;; A new selector or a change of precedence changes the private
  ;; signature. A context or autoload can redeclare the function during
  ;; dispatch, so finish the current call with the original signature.
  ;; GNU computes dispatch values from least to most significant. Keep
  ;; KEYS in that order. CLOS compares the sources most significant first.
  ;; Both sorts preserve the selector priorities within each source.
  (let* ((old (el-generic-function generic))
         (parameters (loop for key in keys collect (cons (car key) (gensym))))
         (name (el-generic-name generic))
         (gf (ensure-generic-function (gensym (el-symbol-name name))
                :lambda-list (mapcar #'cdr parameters)
                :argument-precedence-order (mapcar #'cdr (el-order-keys parameters order #'<))))
         (primary (cond ((some #'el-default-primary-p methods) :default)
                        ((and keys (not (some #'el-method-qualifier methods)))
                         (el-add-missing-primary gf keys name)))))
    (dolist (item methods) (el-add-method gf keys item primary))
    (setf (el-generic-function generic) gf (el-generic-keys generic) keys
          (el-generic-primary generic) primary)
    (fmakunbound (miricl-mop:generic-function-name old))))

(defun el-install-method (generic method)
  ;; Allocate private parameters only for specializers actually present.
  (let* ((keys (el-generic-keys generic))
         (order (el-generic-order generic))
         (primary (el-generic-primary generic))
         (previous (find-if (lambda (old)
                              (and (eq (el-method-qualifier old) (el-method-qualifier method))
                                   (equal (el-method-selectors old) (el-method-selectors method))))
                            (el-generic-methods generic)))
         (methods (cons method (remove previous (el-generic-methods generic)))))
    ;; Until the first method, GNU only records arguments explicitly
    ;; named by a declaration. Add the others in lambda-list order.
    (unless (el-generic-methods generic)
      (setq order (append order (loop for i below (car (el-generic-arity generic))
                                     unless (member i order) collect i))))
    (dolist (entry (el-method-selectors method))
      (pushnew (car entry) keys)
      (let ((source (caar entry)))
        (when (and (consp source) (not (member source order)))
          (setq order (append order (list source))))))
    ;; Preserve the current dispatch through nested method installation
    ;; by a context, derived predicate or class autoload.
    ;; Rebuild without the private error method on adding an auxiliary.
    ;; GNU calls cl-no-primary-method before even an :around can run.
    (if (and (eq keys (el-generic-keys generic))
             (or (not primary) (eq primary :default) (not (el-method-qualifier method)))
             (not (member (el-generic-function generic) *el-loading-generics*)))
        (progn
          (el-add-method (el-generic-function generic) keys method primary)
          (when (el-default-primary-p method) (setf (el-generic-primary generic) :default)))
        (let* ((keys (el-order-keys keys order #'>))
               (keys (loop for source in (remove-duplicates (mapcar #'car keys))
                           append (loop for kind in (el-selector-kinds source keys)
                                        for entry = (find (cons source kind) keys :test #'equal)
                                        when entry collect entry))))
          (el-rebuild-generic generic methods keys order)))
    (setf (el-generic-order generic) order (el-generic-methods generic) methods)))

(defun el-dispatch-values (gf keys arguments)
  (loop with last = nil with arg = nil
        with match-source = nil with matches = nil
        for (source . kind) in keys
        unless (eq last source)
          do (setq last source arg (cond ((integerp source) (nth source arguments))
                                         ((eq kind :extra) t)
                                         (t (funcall (cdr source)))))
        collect
          (cond ((eq kind :extra) t)
                ((consp kind)
                 ;; Recheck live predicates once per source. Only
                 ;; the booleans enter CLOS's dispatch cache.
                 (unless (eql match-source source)
                   (setq match-source source matches
                         (el-funcall (el-intern "cl--derived-type-specializers")
                                     arg (el-derived-types source keys)))
                   (el-list-length matches))
                 (not (null (member (cdr kind) matches))))
                (t (el-selector-value kind arg gf)))))

(defun el-dispatch-generic (generic arguments)
  (let* ((bounds (el-generic-arity generic)) (n (length arguments))
         (*el-method-arguments* arguments))
    ;; Dispatch needs the mandatory arguments. The selected Elisp method
    ;; checks the rest of the call. GNU jsonrpc-shutdown, for example,
    ;; accepts CLEANUP only in its process connection method.
    (when (< n (car bounds))
      (el-signal "wrong-number-of-arguments" (list (el-generic-name generic) n)))
    (let* ((gf (el-generic-function generic))
           (keys (el-generic-keys generic))
           (primary (el-generic-primary generic)))
      (cond ((not keys)
             (if primary (values (funcall gf))
                 (el-missing-method (el-generic-name generic) arguments (el-generic-methods generic))))
            ((and primary (not (cdr keys)) (integerp (caar keys))
                  (case (cdar keys) ((:class :eql :head :array :positioned) t)))
             (values (funcall gf (el-selector-value (cdar keys) (nth (caar keys) arguments) gf))))
            (t
             (let ((values (let ((*el-loading-generics* (cons gf *el-loading-generics*)))
                             (el-dispatch-values gf keys arguments))))
               (unless primary
                 (let ((applicable (compute-applicable-methods gf values)))
                   (unless (loop for method in applicable thereis (null (method-qualifiers method)))
                     (return-from el-dispatch-generic
                       (el-missing-method (el-generic-name generic) arguments applicable)))))
               (values (apply gf values))))))))

(defun el-generic-symbol (name)
  (when (el-guest-form-p name "setf")
    (el-arity name 1 1)
    (let ((reader (el-writable-symbol (second name)))
          (key (el-intern "miriel--generic-setter")))
      (setq name (or (el-get reader key)
                     (el-put reader key (gensym (el-symbol-name reader)))))))
  (el-writable-symbol name))

(defun el-installed-generic (fn)
  ;; Advice wraps the public function cell. Add methods to the same
  ;; underlying dispatcher without displacing any advice.
  (or (gethash fn *el-generics*)
      (when (functionp fn)
        (let ((unwrap (el-intern "advice--cd*r")))
          (when (el-fboundp unwrap)
            (gethash (el-funcall unwrap fn) *el-generics*))))))

(defun el-local-generic (name)
  ;; CL-DEFGENERIC defines NAME itself, even when it aliases another
  ;; generic. A void cell starts over. A temporary ordinary definition
  ;; leaves the named generic's methods available.
  (let* ((fn (el-symbol-function name))
         (saved (and fn (get name 'el-generic)))
         (generic (and saved (gethash saved *el-generics*))))
    ;; Preserve advice around the current dispatcher. An old dispatcher
    ;; restored by FSET does not own the current method table.
    (values (if (and generic (eq generic (el-installed-generic fn))) fn saved)
            generic)))

(defun el-method-owner (name)
  ;; CL-DEFMETHOD follows symbolic aliases until it reaches a name
  ;; with its own generic. The target can be temporarily unbound.
  (when (and (not (get name 'el-generic)) (el-symbol-function name)
             (el-symbol-p (el-symbol-function name)))
    (el-indirect name) ; Check for cycles, including positioned symbols.
    (loop for target = (el-symbol-function name)
          while (and target (el-symbol-p target) (not (get name 'el-generic)))
          do (setq name (el-writable-symbol target))))
  name)

(defun el-ensure-generic (name args parameters &optional doc order)
  (el-list-length order)
  (when (and doc (not (el-string-p doc))) (el-wrong-type "stringp" doc))
  (multiple-value-bind (fn old) (el-local-generic name)
    (let* ((bounds (el-argument-arity name parameters))
           (previous (and old (= (car bounds) (car (el-generic-arity old)))
                          (el-generic-order old)))
           ;; Each listed argument moves to the end of the existing
           ;; precedence order. Omission leaves that order intact.
           (precedence
             (if (null order) previous
                 (remove-duplicates
                  (append previous
                          (loop for arg in order
                                collect (or (position (el-check-symbol arg) parameters :end (car bounds))
                                            (el-error "~A is not a mandatory argument of ~A" arg name))))))))
      (when (and old (el-generic-methods old)
                 (/= (car bounds) (car (el-generic-arity old))))
        (el-error "Incongruent generic signature for ~A" name))
      (let ((generic (or old (make-el-generic :name name
                               :function (ensure-generic-function (gensym (el-symbol-name name))
                                                                  :lambda-list nil)))))
        (when (and (el-generic-keys generic) (not (equal previous precedence)))
          (let ((keys (el-order-keys (el-generic-keys generic) precedence #'>)))
            (unless (equal keys (el-generic-keys generic))
              (el-rebuild-generic generic (el-generic-methods generic) keys precedence))))
        (setf (el-generic-arity generic) bounds (el-generic-order generic) precedence
              (el-generic-parameters generic) parameters)
        (unless old
          (setq fn (lambda (&rest values) (el-dispatch-generic generic values)))
          ;; The CL plist, separate from Elisp's public symbol-plist,
          ;; keeps the same dispatcher available to CL-DEFMETHOD.
          (setf (gethash fn *el-generics*) generic (get name 'el-generic) fn))
        (el-fset name fn doc args)
        generic))))

(def-el "miriel--generic" (name args doc order)
  (el-ensure-generic (el-generic-symbol name) args (el-lambda-parameters args) doc order)
  name)

(def-el "miriel--method" (name qualifier args types function &optional contexts extra description)
  (let* ((symbol (el-method-owner (el-generic-symbol name)))
         (parameters (el-lambda-parameters args))
         (required (el-list-length types))
         (saved (get symbol 'el-generic))
         (installed (el-symbol-function symbol))
         (current (el-installed-generic installed))
         (old (and saved (gethash saved *el-generics*)))
         (keys (and old (el-generic-keys old)))
         (qualifier (when qualifier
                      (cond ((eq qualifier (el-intern ":before")) :before)
                            ((eq qualifier (el-intern ":after")) :after)
                            ((eq qualifier (el-intern ":around")) :around)
                            (t (el-error "Unsupported method qualifier ~S" qualifier)))))
         selectors)
    (when (and installed (not old) (not (el-autoload-p installed)))
      (el-error "~A is already defined as an ordinary function" symbol))
    (when (and description (not (consp description))) (el-wrong-type "consp" description))
    (unless (functionp function) (el-wrong-type "functionp" function))
    (unless (= required (car (el-argument-arity symbol parameters)))
      (el-error "Wrong number of specializers for ~A" symbol))
    (el-list-length contexts)
    (flet ((specialize (source type)
             (unless (eq type t)
               (multiple-value-bind (kind spec) (el-method-selector type)
                 (let ((key (cons source kind)))
                   (push (cons (or (find key keys :test #'equal) key) spec) selectors))))))
      (loop for type in types for i from 0 do (specialize i type))
      (dolist (item contexts)
        (unless (and (= 3 (el-list-length item)) (functionp (third item)))
          (el-error "Invalid context specializer ~S" item))
        (el-check-argument-tree (first item))
        (specialize (or (loop for (source) in keys
                              when (and (consp source) (el-equal (car source) (first item)))
                                return source)
                        (cons (first item) (third item)))
                    (second item))))
    ;; Distinct :extra names distinguish methods with the same ordinary
    ;; specializers. A final constant dispatch position gives the newest
    ;; such method precedence without replacing the existing methods.
    (when extra
      (unless (el-string-p extra) (el-wrong-type "stringp" extra))
      (let ((key (cons extra :extra)))
        (push (cons (or (find key keys :test #'equal) key)
                    (miricl-mop:intern-eql-specializer t))
              selectors)))
    (el-install-method (or old (el-ensure-generic symbol args parameters))
                       (make-el-method :qualifier qualifier :selectors (nreverse selectors)
                                       :body function :description description))
    ;; Unlike CL-DEFGENERIC, adding a method after FMAKUNBOUND restores
    ;; previous methods. Rebind only after validation and installation.
    (unless (eq current old) (el-fset symbol saved))
    name))

(def-el "miriel--call-next-method" (&rest args)
  (let ((*el-method-arguments* (or args *el-method-arguments*)))
    (cond ((functionp *el-next-method*) (funcall *el-next-method*))
          ;; The editor supplies the GNU generic and method records at
          ;; installation time. The error handler itself can be redefined.
          (*el-next-method*
           (apply #'el-funcall (el-intern "cl-no-next-method")
                  (car *el-next-method*) (cdr *el-next-method*) *el-method-arguments*))
          (t (el-signal "cl-no-next-method" args)))))

(def-el "miriel--next-method-p" () (functionp *el-next-method*))

(defvar *el-class-names* (make-hash-table :test 'eq))
(defvar *el-class-options* (make-hash-table :test 'eq))
(defvar *el-slot-types* (make-hash-table :test 'eq))
;; EIEIO instances of one CLOS class can have different record tags.
;; Keep index zero out of the guest's named slots and initargs.
(defclass el-eieio-instance () (record-tag))

(defun el-allocate-object (class tag)
  (let ((object (allocate-instance class)))
    (setf (slot-value object 'record-tag) tag)
    object))

;; GNU's oset-default also accepts instance slots. Store only explicit
;; replacements. Other defaults still run through CLOS shared-initialize.
(defvar *el-instance-defaults* (make-hash-table :test 'eq))

(defun el-class (designator &optional (errorp t))
  (when (el-enabled-position-p designator) (setq designator (el-check-symbol designator)))
  (or (gethash designator *el-classes*)
      (and (gethash designator *el-class-names*) designator)
      (when errorp (el-wrong-type "class-p" designator))))

(defun el-defined-class-p (class)
  ;; A complete DEFCLASS stores even an empty option list.
  (nth-value 1 (gethash class *el-class-options*)))

(defun el-class-descriptor (class)
  (when class
    (el-get (gethash class *el-class-names*) (el-intern "cl--class"))))

(defun el-publish-class (name class description &optional complete)
  ;; Both public designators identify the same private dispatch class.
  (let* ((prototype (and complete (el-class-prototype class)))
         (record (el-funcall (el-intern "miriel--publish-class") description prototype)))
    (setf (gethash name *el-classes*) class (gethash record *el-classes*) class
          (gethash class *el-class-names*) name)
    (when prototype
      (setf (slot-value prototype 'record-tag) record
            (gethash class *el-class-options*)
            (el-funcall (el-intern "eieio--class-options") record)))))

(defun el-layout-slots (class)
  ;; DEFCLASS copies every visible inherited slot into the direct layout.
  ;; A pending parent contributes ancestry only. CLOS may also expose
  ;; slots through it, including new ones when the parent finishes loading.
  (let ((direct (miricl-mop:class-direct-slots class))
        (slots (remove 'record-tag (miricl-mop:class-slots class)
                       :key #'miricl-mop:slot-definition-name)))
    (if (= (length direct) (length slots)) slots
        (loop for slot in slots
              when (find (miricl-mop:slot-definition-name slot) direct
                         :key #'miricl-mop:slot-definition-name)
                collect slot))))

(defun el-full-class (designator &optional (errorp t) gf)
  ;; Ordinary FIND-CLASS is inert. Dispatch on class names and explicit
  ;; parent queries, like GNU eieio--full-class-object, force the constructor.
  (let ((class (el-class designator errorp)))
    (when (and class (not (el-defined-class-p class)))
      (let* ((name (gethash class *el-class-names*))
             (fn (el-symbol-function name)))
        (when (el-autoload-p fn)
          (let ((*el-loading-generics* (cons gf *el-loading-generics*)))
            (el-load-autoload name fn)))
        (unless (el-defined-class-p class)
          (el-error "Autoload failed to define class ~A" name))))
    class))

(defun el-autoload-class (name supers file doc)
  (setq name (el-writable-symbol name))
  (el-list-length supers)
  (unless (el-string-p file) (el-wrong-type "stringp" file))
  (unless (el-class name nil)
    ;; EDE declares classes before all their parents are known. Attach
    ;; only known parents until DEFCLASS fills in this same CLOS class.
    (let* ((parents (loop for super in supers
                          for parent = (el-class (el-check-symbol super) nil)
                          when parent collect parent))
           (class (miricl-mop:ensure-class (gensym (el-symbol-name name))
                    :direct-superclasses
                    (or parents (list (el-class (el-intern "eieio-default-superclass"))))))
           (compat (el-value (el-intern "eieio-backward-compatibility")))
           (autoload (el-intern "autoload")))
      (el-publish-class name class
        (el-funcall (el-intern "miriel--class-description") name
                    (mapcar #'el-class-descriptor (miricl-mop:class-direct-superclasses class))
                    nil nil t))
      (when compat (el-set name name))
      (el-funcall autoload name file doc)
      (el-funcall autoload (el-intern (concatenate 'string (el-symbol-name name) "-p")) file "")
      (when compat
        (el-funcall autoload (el-intern (concatenate 'string (el-symbol-name name) "-child-p")) file "")))))

(defun el-object-class (object &optional (errorp t))
  (let ((class (class-of object)))
    (if (gethash class *el-class-names*) class
        (when errorp (el-wrong-type "eieio-object-p" object)))))

(defun el-type-bound (number bound lower)
  (let ((limit (if (consp bound) (car bound) bound)))
    (cond ((eq bound (el-intern "*")) t)
          ((or (not (realp limit)) (and (consp bound) (cdr bound)))
           (el-error "Invalid type bound ~S" bound))
          (lower (if (consp bound) (> number limit) (>= number limit)))
          (t (if (consp bound) (< number limit) (<= number limit))))))

(defun el-typep (object type &optional path)
  ;; Never pass an Elisp type form to CL TYPEP. In particular, predicates in
  ;; SATISFIES go through Elisp's own function cells.
  ;; GNU cl-deftype can precompute a predicate for NAME and (NAME).
  ;; Other uses expand the type with the supplied, unevaluated arguments.
  (let* ((name (if (consp type) (car type) type))
         (args (and (consp type) (cdr type)))
         (predicate (and (null args) (el-get name (el-intern-literal "cl-deftype-satisfies")))))
    (when predicate (return-from el-typep (el-funcall predicate object)))
    (let ((expander (el-get name (el-intern-literal "cl-deftype-handler"))))
      (when expander
        (when (member type path :test #'el-equal) (el-error "Circular derived type"))
        (return-from el-typep (el-typep object (el-apply expander args) (cons type path))))))
  (cond
    ((null type) nil) ((eq t type) t)
    ((consp type)
     (when (member type path) (el-signal "circular-list" (list type)))
     (el-list-length type)
     (let ((op (el-symbol-name (el-check-symbol (first type))))
           (args (cdr type)) (path (cons type path)))
       (flet ((match (item) (el-typep object item path)))
         (cond
           ((equal op "or") (some #'match args))
           ((equal op "and") (every #'match args))
           ((equal op "not") (el-arity type 1 1) (not (match (second type))))
           ((equal op "eql") (el-arity type 1 1) (eql object (second type)))
           ((member op '("member" "cl-member") :test #'equal) (not (null (member object args))))
           ((equal op "satisfies") (el-arity type 1 1) (el-funcall (second type) object))
           ((equal op "list-of")
            (el-arity type 1 1)
            (and (listp object) (el-list-length object)
                 (every (lambda (item) (el-typep item (second type) path)) object)))
           ((member op '("number" "real" "integer" "float") :test #'equal)
            (el-arity type 0 2)
            (and (match (first type))
                 (or (null args) (el-type-bound object (second type) t))
                 (or (null (cdr args)) (el-type-bound object (third type) nil))))
           (t (el-error "Unsupported type specifier ~A" op))))))
    ((gethash type *el-classes*) (typep object (el-class type)))
    ((gethash type *el-structure-classes*) (typep object (gethash type *el-structure-classes*)))
    (t
     (let ((name (el-symbol-name (el-check-symbol type))))
       (cond
         ((equal name "eieio-object") (not (null (el-object-class object nil))))
         ((equal name "class") (not (null (el-class object nil))))
         ((equal name "null") (null object))
         ((equal name "atom") (atom object))
         ((equal name "real") (realp object))
         ((equal name "fixnum") (integerp object))
         ((member name '("character" "string-char") :test #'equal)
          (and (integerp object) (<= 0 object 255)))
         (t
          (let ((predicate (el-intern (concatenate 'string name "p"))))
            (el-funcall (if (el-symbol-function predicate) predicate
                            (el-intern (concatenate 'string name "-p")))
                        object))))))))

(def-el "miriel--typep" (object type) (not (null (el-typep object type))))

(defun el-slot-type (class name)
  (loop for owner in (miricl-mop:class-precedence-list class)
        for entry = (assoc name (gethash owner *el-slot-types*))
        when entry return entry))

(defun el-check-slot-value (class-name name type value)
  (unless (or (eq type t) (el-value (el-intern "eieio-skip-typecheck"))
              (el-typep value type))
    (el-signal "invalid-slot-type" (list class-name name type value)))
  value)

(defun el-slot-initializer (class-name name type function allow-nil)
  (lambda ()
    (let ((value (funcall function)))
      (unless (and allow-nil (null value))
        (el-check-slot-value class-name name type value))
      value)))

(defun el-class-option (key options)
  (cadr (el-plist-member options (el-intern key))))

(defun el-check-options (options &optional classp)
  (unless (evenp (el-list-length options)) (el-error "Missing value in options"))
  ;; GNU allows arbitrary class option keys. Only the known keywords
  ;; affect class initialization. Slot declarations have their own rules.
  (unless classp
    (loop for (key) on options by #'cddr
          unless (el-keyword-p key) do (el-wrong-type "keywordp" key))))

(defun el-direct-slot (class-name parents spec initializer allow-nil)
  (let ((name (el-writable-symbol (first spec))) (options (rest spec)))
    (el-check-options options)
    (let* ((initarg (el-check-symbol (el-class-option ":initarg" options)))
           (form (el-class-option ":initform" options))
           (allocation (el-class-option ":allocation" options))
           ;; In EIEIO, overriding an inherited class slot retains its
           ;; allocation even when the new spec only gives an initform.
           (shared (or (eq allocation (el-intern ":class"))
                       (some (lambda (parent)
                               (let ((slot (el-slot parent name nil)))
                                 (and slot (eq :class (miricl-mop:slot-definition-allocation slot)))))
                             parents)))
           (inherited (some (lambda (parent) (el-slot-type parent name)) parents))
           (type (el-plist-member options (el-intern ":type")))
           (test (cond (type (cadr type)) (inherited (cdr inherited)) (t t))))
      (when (and allocation (not (eq allocation (el-intern ":class")))
                 (not (eq allocation (el-intern ":instance"))))
        (el-error "Bad allocation for ~A" name))
      (when (and inherited type (not (el-equal test (cdr inherited))))
        (el-error "Cannot override the type of inherited slot ~A" name))
      (when (and initializer (not (functionp initializer))) (el-wrong-type "functionp" initializer))
      ;; A literal of the wrong type is a class-definition error. Keep
      ;; executable initializers dormant until their normal CLOS call.
      (when (and initializer (not (eq test t)) (el-literal-form-p form)
                 (not (and allow-nil (null form))))
        (el-check-slot-value class-name name test (el-literal-value form)))
      (values
       (append (list :name name :allocation (if shared :class :instance)
                     :initargs (and (not shared) initarg (list initarg)))
               (when initializer
                 (list :initform form
                       :initfunction (el-slot-initializer class-name name test initializer allow-nil))))
       (cons name test)))))

(def-el "miriel--defclass" (name supers slots options initializers)
  (setq name (el-writable-symbol name))
  (el-list-length supers)
  (el-check-options options t)
  (unless (= (el-list-length slots) (el-list-length initializers))
    (el-error "Mismatched slot initializers"))
  (let* ((root (el-intern "eieio-default-superclass"))
         (parents (mapcar #'el-class (or supers (unless (eq name root) (list root)))))
         (slot-parents (remove-if-not #'el-defined-class-p parents))
         (old (el-class name nil))
         (retained (when (and old (el-defined-class-p old))
                     (loop for slot in (miricl-mop:class-direct-slots old)
                           when (eq :class (miricl-mop:slot-definition-allocation slot))
                             collect (miricl-mop:slot-definition-name slot))))
         (allow-nil (el-class-option ":allow-nil-initform" options))
         (direct nil) (types nil) (defaults nil))
    (when (or (/= (length parents) (length (remove-duplicates parents)))
              (and old (some (lambda (c) (member old (miricl-mop:class-precedence-list c))) parents)))
      (el-error "Invalid parent list for ~A" name))
    (loop for slot in slots for init in initializers do
      (unless (consp slot) (el-wrong-type "consp" slot))
      (when (assoc (car slot) types) (el-error "Duplicate slot ~A" (car slot)))
      (multiple-value-bind (spec type) (el-direct-slot name slot-parents slot init allow-nil)
        (push spec direct)
        (push type types)))
    ;; CLOS combines slot definitions in precedence order.  Give inherited
    ;; slots their EIEIO positions ahead of any new slots.  An explicit
    ;; :class allocation here also gives each subclass separate storage.
    (let ((inherited nil))
      (dolist (parent slot-parents)
        (dolist (slot (miricl-mop:class-direct-slots parent))
          (let ((key (miricl-mop:slot-definition-name slot)))
            (unless (find key inherited :key #'second)
              (let ((override (find key direct :key #'second))
                    (default (assoc key (gethash parent *el-instance-defaults*))))
                (when (and default (not (getf override :initfunction)))
                  (push (cons key (cdr default)) defaults))
                (when override (setq direct (delete override direct)))
                (push (or override
                          (list :name key :allocation (miricl-mop:slot-definition-allocation slot)))
                      inherited))))))
      (setq direct (nreconc inherited (nreverse direct))))
    (let* ((description (el-funcall (el-intern "miriel--class-description") name
                                    (mapcar #'el-class-descriptor parents) slots (copy-list options)))
           (class (handler-case
                     (miricl-mop:ensure-class (if old (class-name old) (gensym (el-symbol-name name)))
                                              :direct-superclasses
                                              (or parents (list (find-class 'el-eieio-instance)))
                                              :direct-slots direct)
                   (elisp-error (c) (error c))
                   (error () (el-error "Invalid class definition for ~A" name)))))
      ;; CLOS retains shared slots across redefinition. GNU EIEIO replaces
      ;; their values while preserving the identities of existing instances.
      (dolist (key retained)
        (let ((slot (el-slot class key nil)))
          (when (and slot (eq :class (miricl-mop:slot-definition-allocation slot)))
            (let ((object (miricl-mop:class-prototype class))
                  (init (miricl-mop:slot-definition-initfunction slot)))
              (if init (setf (slot-value object key) (funcall init))
                  (slot-makunbound object key))))))
      (el-publish-class name class description t)
      (setf (gethash class *el-slot-types*) types)
      (if defaults (setf (gethash class *el-instance-defaults*) defaults)
          (remhash class *el-instance-defaults*))
      (when (el-value (el-intern "eieio-backward-compatibility")) (el-set name name))
      (el-put name (el-intern "variable-documentation") (el-class-option ":documentation" options))
      name)))

(defun el-slot (class name &optional (errorp t) aliases)
  ;; The GNU slot index does not exist until the class is fully defined.
  (unless (el-defined-class-p class) (el-wrong-type "hash-table-p" nil))
  (let ((slots (el-layout-slots class)) (key (el-check-symbol name)))
    (or (find key slots :key #'miricl-mop:slot-definition-name)
        (and aliases (el-value (el-intern "eieio-backward-compatibility"))
             (find-if (lambda (item) (member key (miricl-mop:slot-definition-initargs item))) slots))
        (when errorp (el-signal "invalid-slot-name" (list (gethash class *el-class-names*) name))))))

(defun el-validate-slot (class name value)
  (el-check-slot-value (gethash class *el-class-names*) name
                       (cdr (el-slot-type class name)) value))

(def-el "miriel--allocate-instance" (name)
  (let* ((class (el-full-class name))
         (abstract (el-class-option ":abstract" (gethash class *el-class-options*))))
    (when abstract (el-error "Cannot instantiate abstract class ~A" name))
    (el-allocate-object class (el-class-descriptor class))))

(def-el "miriel--initialize-instance" (object args defaults)
  (let* ((class (el-object-class object))
         (slots (el-layout-slots class)))
    (unless (evenp (el-list-length args)) (el-error "Missing constructor argument"))
    (if defaults
        ;; Run only the compiled defaults whose slots lack an initarg.
        ;; The overridable Elisp shared-initialize receives the original
        ;; plist and is responsible for installing explicit values.
        (shared-initialize
         object (loop with overrides = (gethash class *el-instance-defaults*)
                      for slot in slots
                      for name = (miricl-mop:slot-definition-name slot)
                      for override = (assoc name overrides)
                      when (and (eq :instance (miricl-mop:slot-definition-allocation slot))
                                (or override (miricl-mop:slot-definition-initfunction slot))
                                (loop for (key) on args by #'cddr
                                      never (member key (miricl-mop:slot-definition-initargs slot))))
                        if override
                          do (unless (or (slot-boundp object name)
                                         (eq (cdr override) (el-value (el-intern "eieio--unbound"))))
                               (setf (slot-value object name) (cdr override)))
                        else collect name))
        (loop for (key value) on (copy-list args) by #'cddr
              for slot = (find-if (lambda (item) (member key (miricl-mop:slot-definition-initargs item)))
                                  slots) do
          (el-check-symbol key)
          (if slot (el-slot-set object (miricl-mop:slot-definition-name slot) value)
              (el-funcall (el-intern "slot-missing") object key (el-intern "oset") value))))))

(defun el-slot-value (object name)
  (let* ((class (el-object-class object nil))
         (name (el-check-symbol name))
         (slot (and class (el-slot class name nil t)))
         (key (and slot (miricl-mop:slot-definition-name slot))))
    (cond ((null class) (el-nonclass-slot object name))
          ((null slot) (el-funcall (el-intern "slot-missing") object name (el-intern "oref")))
          ((slot-boundp object key) (slot-value object key))
          ((or (eq :class (miricl-mop:slot-definition-allocation slot))
               (el-value (el-intern "eieio-skip-typecheck")))
           (el-value (el-intern "eieio--unbound")))
          (t (el-funcall (el-intern "slot-unbound") object class name (el-intern "oref"))))))

(defun el-slot-set (object name value)
  (let* ((class (el-object-class object nil))
         (name (el-check-symbol name))
         (slot (and class (el-slot class name nil t)))
         (key (and slot (miricl-mop:slot-definition-name slot))))
    (cond ((null class) (el-nonclass-slot object name value))
          ((null slot)
           (el-funcall (el-intern "slot-missing") object name (el-intern "oset") value))
          ((eq value (el-value (el-intern "eieio--unbound")))
           (slot-makunbound object key)
           value)
          (t (el-validate-slot class key value)
             (setf (slot-value object key) value)))))

(defun el-instance-default (class slot)
  (let ((override (assoc (miricl-mop:slot-definition-name slot) (gethash class *el-instance-defaults*)))
        (init (miricl-mop:slot-definition-initfunction slot)))
    (cond (override (cdr override)) (init (funcall init))
          (t (el-value (el-intern "eieio--unbound"))))))

(defun el-slot-default (object name)
  (let* ((class (or (el-object-class object nil) (el-class object)))
         (slot (el-slot class name nil t)))
    (cond ((null slot) (el-funcall (el-intern "slot-missing") object name (el-intern "oref-default")))
          ((eq :class (miricl-mop:slot-definition-allocation slot))
           (el-slot-value (miricl-mop:class-prototype class) name))
          (t (let ((value (el-instance-default class slot)))
               (cond ((or (not (eq value (el-value (el-intern "eieio--unbound"))))
                          (el-value (el-intern "eieio-skip-typecheck"))) value)
                     ((el-symbol-p object) (el-wrong-type "arrayp" object))
                     (t (el-funcall (el-intern "slot-unbound") object class
                                    (gethash class *el-class-names*) (el-intern "oref-default")))))))))

(defun el-set-slot-default (name key value)
  (let* ((class (el-class name))
         (slot (el-slot class key t t))
         (key (miricl-mop:slot-definition-name slot)))
    (if (eq :class (miricl-mop:slot-definition-allocation slot))
        (el-slot-set (miricl-mop:class-prototype class) key value)
        (progn
          (el-slot-set (el-class-prototype class) key value)
          (el-funcall (el-intern "miriel--describe-slot-default") (el-class-descriptor class) key value)
          (let ((entry (assoc key (gethash class *el-instance-defaults*))))
            (if entry (setf (cdr entry) value)
                (push (cons key value) (gethash class *el-instance-defaults*))))
          value))))

(defun el-slot-boundp (object name)
  (let* ((class (el-class object nil))
         (slot (el-slot (or class (el-object-class object)) name t t))
         (key (miricl-mop:slot-definition-name slot)))
    (cond ((null class) (slot-boundp object key))
          ((eq (miricl-mop:slot-definition-allocation slot) :class)
           (slot-boundp (miricl-mop:class-prototype class) key))
          (t (not (eq (el-instance-default class slot) (el-value (el-intern "eieio--unbound"))))))))

(defun el-find-class (symbol &optional errorp) (el-class-descriptor (el-class symbol errorp)))
(defun el-class-name (symbol) (gethash (el-class symbol) *el-class-names*))
(defun el-object-name (object) (gethash (el-object-class object) *el-class-names*))

(defun el-class-slots (name)
  (loop for slot in (el-layout-slots (el-class name))
        when (eq (miricl-mop:slot-definition-allocation slot) :instance)
          collect slot))

(def-el "miriel--install-eieio" ()
  (el-primitives
   ("find-class" (symbol &optional errorp) el-find-class)
   ("eieio-defclass-autoload" (name supers file doc) el-autoload-class)
   ("eieio-class-name" (class) el-class-name)
   ("eieio-object-class-name" (object) el-object-name)
   ("eieio-object-class" (object) el-object-name)
   ("slot-value" (object slot) el-slot-value)
   ("slot-boundp" (object slot) el-slot-boundp)
   ("eieio-oref-default" (class slot) el-slot-default)
   ("eieio-oset-default" (class slot value) el-set-slot-default)
   ("eieio-oset" (object slot value) el-slot-set))
  (def-el "class-p" (class) (not (null (el-class class nil))))
  (def-el "eieio--full-class-object" (class)
    (or (el-class-descriptor (el-full-class class (not (el-symbol-p class)))) class))
  (def-el "eieio-object-p" (object) (not (null (el-object-class object nil))))
  (def-el "class-option" (class option)
    (second (el-plist-member (gethash (el-class class) *el-class-options*) option)))
  (def-el "same-class-p" (object class) (eq (el-object-class object) (el-class class)))
  (def-el "object-of-class-p" (object class)
    (el-object-class object)
    (typep object (el-class class)))
  (def-el "child-of-class-p" (child class)
    (let ((current (el-full-class child)))
      (not (null (member (el-class class) (miricl-mop:class-precedence-list current))))))
  (def-el "slot-exists-p" (object slot)
    (not (null (el-slot (or (el-class object nil) (el-object-class object)) slot nil))))
  (def-el "slot-makeunbound" (object slot)
    (el-slot-set object slot (el-value (el-intern "eieio--unbound"))))
  t)

(def-el "miriel--set-accessor" (reader object value)
  (let ((setter (el-get reader (el-intern "miriel--generic-setter"))))
    (unless setter (el-error "No setter for ~A" reader))
    (el-funcall setter value object)))
