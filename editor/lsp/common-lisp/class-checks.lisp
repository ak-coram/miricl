;;;; Syntax local to a class, condition or structure definition. Superclasses
;;;; may be forward references. Never expand type specifiers or initforms.
(in-package #:miricl-lsp)

(defun class-option-key (site)
  (multiple-value-bind (owner name) (lint-symbol site)
    (when (equal owner "KEYWORD") (find-symbol name (symbol-package :type)))))

(defun invalid-docstring-p (site)
  ;; Very long strings are opaque in the editor tree.
  (not (member (node-kind site) '(:string :opaque :quoted))))

(defun lint-slot-options (op options custom)
  ;; Readers, writers, accessors and initargs may repeat. Unknown slot
  ;; options may be supplied by a metaclass. Only track the singletons.
  (let ((seen nil)
        (single (if (eq op 'defstruct) '(:type :read-only) '(:type :initform :allocation :documentation))))
    (loop for tail on options by #'cddr
          for site = (first tail) for value = (second tail) for key = (class-option-key site) do
      (cond
        ((not value)
         (lint-finding site "invalid-slot-option"
           (if (eq op 'defstruct) "Expected a slot option and its value after the initial value."
               "Slot options require a name and a value. Use :INITFORM to supply a default.")))
        ((non-symbol-site-p site)
         (lint-finding site "invalid-slot-option" "A slot option name must be a symbol."))
        ((member key seen)
         (lint-finding site "duplicate-slot-option" "This option can appear only once per slot."))
        ((eq op 'defstruct)
         (when (member key single) (push key seen)))
        (t
         (when (member key single) (push key seen))
         (let ((problem
                 (case key
                   ((:accessor :reader)
                    (when (or (non-symbol-site-p value) (lint-empty-list-p value))
                      "A reader or accessor name must be a non-NIL symbol."))
                   (:writer (when (invalid-function-name-p value) "A writer name must be a symbol or (SETF symbol)."))
                   (:initarg (when (non-symbol-site-p value) "An initialization argument name must be a symbol."))
                   (:allocation
                    (when (and (not custom) (or (structure-symbol value) (non-symbol-site-p value))
                               (not (member (class-option-key value) '(:class :instance))))
                      "Slot allocation must be :CLASS or :INSTANCE."))
                   (:documentation (when (invalid-docstring-p value) "Slot documentation must be a string.")))))
           (when problem (lint-finding value "invalid-slot-option" problem))))))))

(defun lint-class-slots (doc op slots seen &optional custom)
  (loop for slot in slots
        for parts = (lint-list-items slot)
        for site = (or (first parts) slot)
        ;; DEFSTRUCT compares symbol names by STRING=, including names
        ;; in different packages. CLOS compares the actual symbols.
        for id = (cond ((and (eq (node-kind site) :list) (not (parts site)))
                        (if (eq op 'defstruct) "NIL" '("COMMON-LISP" . "NIL")))
                       ((eq op 'defstruct)
                        (when (atom-text site) (package-designator site (context-at doc (node-start site)))))
                       (t (structure-symbol site))) do
    (unless (and (not parts) (parts slot))
      (cond ((non-symbol-site-p site)
             (lint-finding site "invalid-slot" "A slot name must be a symbol."))
            ((and (eq op 'defclass)
                  (or (equal (car id) "KEYWORD") (equal id '("COMMON-LISP" . "T"))
                      (equal id '("COMMON-LISP" . "NIL"))))
             (lint-finding site "invalid-slot" "A class slot name must be a valid variable name."))
            ((repeated-name-p id seen)
             (lint-finding site "duplicate-slot" "This slot name is already present in the definition."))
            ;; DEFSTRUCT permits any initializer, even a keyword like :TYPE.
            ((cdr parts)
             (lint-slot-options op (if (eq op 'defstruct) (cddr parts) (cdr parts)) custom))))))

(defun lint-default-initargs (items)
  (let ((seen (make-hash-table :test 'equal)))
    (loop for tail on items by #'cddr
          for site = (first tail) do
      (cond ((not (cdr tail))
             (lint-finding site "invalid-class-option" "Missing default initialization form."))
            ((non-symbol-site-p site)
             (lint-finding site "invalid-class-option" "An initialization argument name must be a symbol."))
            ((repeated-name-p (if (lint-empty-list-p site) '("COMMON-LISP" . "NIL") (structure-symbol site)) seen)
             (lint-finding site "duplicate-default-initarg" "This initialization argument already has a default."))))))

(defun lint-class-options (op options)
  (let ((seen nil) (custom nil)
        (specific (if (eq op 'defclass) :metaclass :report)))
    (loop for option in options
          for parts = (lint-list-items option) for site = (first parts)
          for key = (class-option-key site) for value = (second parts) do

      (cond
        ((not site)
         (setf custom t)
         (when (or (invalid-list-p option) (lint-empty-list-p option))
           (lint-finding option "invalid-class-option" "Expected a nonempty option list.")))
        ((non-symbol-site-p site)
         (lint-finding site "invalid-class-option" "An option name must be a symbol."))
        ((member key seen)
         (lint-finding site "duplicate-class-option" "This option can appear only once per definition."))
        ((or (eq key specific) (member key '(:default-initargs :documentation)))
         (push key seen)
         (cond
           ((eq key :default-initargs) (lint-default-initargs (cdr parts)))
           ((or (not value) (cddr parts))
            (lint-finding site "invalid-class-option" "This option takes one value."))
           ((eq key :metaclass)
            (when (or (non-symbol-site-p value) (lint-empty-list-p value))
              (lint-finding value "invalid-class-option" "A metaclass name must be a non-NIL symbol."))
            (setf custom (not (eq (standard-token value) 'standard-class))))
           ((and (eq key :documentation) (invalid-docstring-p value))
            (lint-finding value "invalid-class-option" "Documentation must be a string."))
           ((and (eq key :report) (invalid-docstring-p value) (non-symbol-site-p value)
                 (or (not (eq (node-kind value) :list))
                     (let ((name (first (lint-list-items value))))
                       (and (structure-symbol name) (not (eq (standard-token name) 'lambda))))))
            (lint-finding value "invalid-class-option" "A report must be a string, a symbol or a lambda expression."))))))
    custom))

(defun lint-superclasses (op name supers)
  (if (invalid-list-p supers)
      (lint-finding supers "invalid-superclass" "Expected a list of superclass names.")
      (let* ((items (lint-list-items supers)) (id (structure-symbol name))
             (seen (when (cdr items) (make-hash-table :test 'equal))))
        (loop for site in items
              for parent = (structure-symbol site) do
          (cond ((or (non-symbol-site-p site) (and (eq op 'defclass) (lint-empty-list-p site)))
                 (lint-finding site "invalid-superclass" "Expected a superclass name."))
                ((and parent (equal id parent))
                 (lint-finding site "invalid-superclass" "A class cannot be its own superclass."))
                ((repeated-name-p parent seen)
                 (lint-finding site "invalid-superclass" "Repeated direct superclass.")))))))

(defun lint-structure-options (doc options slots)
  ;; Track interactions only among standard options. In particular a
  ;; :PREDICATE NIL suppresses the predicate on an unnamed representation.
  (let ((seen nil) (typed nil) (named nil) (predicate nil) (offset nil) (printer nil)
        (constructor nil) (known t))
    (loop for option in options
          for parts = (lint-list-items option)
          for site = (or (first parts) option)
          for key = (class-option-key site) for value = (second parts) do

      (cond
        ((member key seen)
         (lint-finding site "duplicate-class-option" "This option can appear only once per structure."))
        ((member key '(:constructor :conc-name :copier :predicate :include :initial-offset :type :named
                       :print-function :print-object))
         (unless (eq key :constructor) (push key seen))
         (cond
           ((case key
              (:include (not value))
              ((:initial-offset :type) (or (not value) (cddr parts)))
              (:constructor (cdddr parts))
              (:named value)
              (otherwise (cddr parts)))
            (lint-finding site "invalid-class-option" "Wrong number of arguments for this structure option."))
           ((and value (member key '(:constructor :copier :predicate :include)) (non-symbol-site-p value))
            (lint-finding value "invalid-class-option" "Expected a symbol for this name."))
           (t
            (case key
              (:type (setf typed t))
              (:named (setf named t))
              (:predicate (unless (or (lint-empty-list-p value)
                                      (and value (not (atom-text value))))
                            (setf predicate site)))
              (:include (lint-class-slots doc 'defstruct (cddr parts) slots))
              (:initial-offset
               (if (minusp (or (decimal-constant (atom-text value)) 0))
                   (lint-finding value "invalid-class-option" "An initial offset must be a nonnegative integer.")
                   (setf offset site)))
              ((:print-function :print-object)
               (if printer
                   (lint-finding site "invalid-class-option" "Choose either :PRINT-FUNCTION or :PRINT-OBJECT.")
                   (setf printer site)))
              (:constructor
               (let ((disable (lint-empty-list-p value)) (parameters (third parts)))
                 (when (or (eq constructor :disabled) (and constructor disable))
                   (lint-finding site "invalid-class-option" "(:CONSTRUCTOR NIL) excludes other constructors."))
                 (setf constructor (if disable :disabled :enabled))
                 ;; BOA parameters can include temporary variables that
                 ;; do not name slots. Only check the binding syntax.
                 (when parameters
                   (if (invalid-list-p parameters)
                       (lint-finding parameters "invalid-class-option" "Expected a constructor lambda list.")
                       (lint-ordinary-bindings parameters)))))))))
        (t (setf known nil))))
    (when (and printer typed)
      (lint-finding printer "invalid-class-option" "A :TYPE structure cannot specify a printer."))
    (when (and known offset (not typed))
      (lint-finding offset "invalid-class-option" ":INITIAL-OFFSET requires :TYPE."))
    (when (and known predicate typed (not named))
      (lint-finding predicate "invalid-class-option" "A predicate on a :TYPE structure requires :NAMED."))))

(defun lint-class-definition (doc op args head)
  (let* ((structure (eq op 'defstruct)) (first (first args))
         (spec (and structure (lint-list-items first)))
         (name (or (first spec) first)) (slots (third args))
         (seen (make-hash-table :test 'equal)))
    (cond
      ((or (not name) (and (not structure) (not slots)))
       (lint-finding head "invalid-class"
         (if structure "Expected a structure name." "Expected a name, superclass list and slot list.")))
      ((and structure (not spec) (parts first))) ; uncertain name and options
      ((or (non-symbol-site-p name) (and (eq op 'defclass) (lint-empty-list-p name)))
       (lint-finding name "invalid-class" "Expected a symbol naming the definition."))
      (structure
       (lint-structure-options doc (cdr spec) seen)
       (let ((body (rest args)))
         (when (and body (eq (node-kind (first body)) :string)) (pop body))
         (lint-class-slots doc op body seen)))
      (t
       (lint-superclasses op name (second args))
       (let ((custom (lint-class-options op (cdddr args))))
         (if (invalid-list-p slots)
             (lint-finding slots "invalid-slot" "Expected a list of slot descriptions.")
             (lint-class-slots doc op (lint-list-items slots) seen custom)))))))

;; Qualifiers are non-lists. In particular, NIL can be the entire
;; lambda list. An opaque reader form could hide a list or a qualifier.
(defun method-lambda-tail (items)
  (loop while items for item = (first items) do
    (when (or (eq (node-kind item) :list) (lint-empty-list-p item)) (return items))
    (unless (member (node-kind item) '(:atom :string :vector)) (return nil))
    (pop items)
    finally (return (values nil (not items)))))

(defun invalid-specializer-p (site)
  ;; A custom method class might understand additional specializers.
  ;; Recognize malformed EQL and standard compound types used as classes.
  (if (eq (node-kind site) :list)
      (let ((items (lint-list-items site)))
        (case (standard-token (first items))
          (eql (or (not (second items)) (cddr items)))
          ((and or not satisfies member integer mod signed-byte unsigned-byte cons) t)))
      (non-symbol-site-p site)))

(defun lint-specialized-parameters (parameters)
  (let* ((items (lint-list-items parameters))
         (seen (when (cdr items) (make-hash-table :test 'equal))))
    (loop for tail on items
          for item = (first tail) do
      (case (lint-parameter-kind item t)
        (:variable (lint-variable-site item :parameter seen))
        (:group
         (let* ((spec (lint-list-items item)) (specializer (second spec)))
           (unless spec (return))
           (cond ((cddr spec)
                  (lint-finding item "invalid-method" "Expected a variable and at most one specializer."))
                 ((and specializer (invalid-specializer-p specializer))
                  (lint-finding specializer "invalid-specializer" "Expected a class name or (EQL form)."))
                 (t (lint-variable-site (first spec) :parameter seen)))))
        ((&optional &rest &key &aux)
         ;; Only required arguments can be specialized. The remaining
         ;; parameters permit the usual initial forms and supplied-p names.
         (when (consp (lint-ordinary-arity tail t)) (lint-parameter-bindings tail seen))
         (return))
        (otherwise (return))))))

(defun lint-method-definition (args head)
  ;; In a DEFMETHOD, ARGS starts with the function name. In a DEFGENERIC
  ;; method description it starts with the :METHOD keyword instead.
  (if (and args (invalid-function-name-p (first args)))
      (lint-finding (first args) "invalid-method" "Expected a function name.")
      (multiple-value-bind (tail missing) (method-lambda-tail (cdr args))
        (cond (missing (lint-finding head "invalid-method" "Expected a specialized lambda list."))
              (tail (lint-specialized-parameters (first tail)))))))

(defun lint-generic-parameters (parameters)
  ;; Return the required variables only for a complete, understood list.
  (let ((items (lint-list-items parameters)) (required nil) (mode :required))
    (when (invalid-list-p parameters)
      (lint-finding parameters "invalid-generic" "Expected a generic function lambda list.")
      (return-from lint-generic-parameters))
    (loop for item in items do
      (case (lint-parameter-kind item t)
        (:variable (when (eq mode :required) (push item required)))
        ((&optional &rest &key) (setf mode :other))
        (&allow-other-keys)
        (&aux
         (lint-finding item "invalid-generic" "A generic function lambda list cannot contain &AUX.")
         (return-from lint-generic-parameters))
        (:group
         (let ((spec (lint-list-items item)))
           (unless spec (return-from lint-generic-parameters))
           (when (or (eq mode :required) (cdr spec))
             (lint-finding item "invalid-generic"
               (if (eq mode :required) "Required parameters in DEFGENERIC must be symbols."
                   "Specify defaults and supplied-p variables in methods."))
             (return-from lint-generic-parameters))))
        (otherwise (return-from lint-generic-parameters))))
    (when (lint-ordinary-bindings parameters) (values required t))))

(defun lint-precedence-order (site order required)
  (let ((remaining (make-hash-table :test 'equal)))
    (dolist (item required)
      (let ((id (structure-symbol item)))
        (when (or (not id) (repeated-name-p id remaining)) (return-from lint-precedence-order))))
    (loop for item in order for id = (structure-symbol item) do
      (unless id (return-from lint-precedence-order))
      (unless (remhash id remaining)
        (lint-finding item "invalid-generic" "List each required parameter exactly once in the precedence order.")
        (return-from lint-precedence-order)))
    (when (plusp (hash-table-count remaining))
      (lint-finding site "invalid-generic" "The precedence order omits a required parameter."))))

(defun lint-generic-definition (args head)
  (unless (second args)
    (lint-finding head "invalid-generic" "Expected a function name and a generic function lambda list.")
    (return-from lint-generic-definition))
  (when (invalid-function-name-p (first args))
    (lint-finding (first args) "invalid-generic" "Expected a function name.")
    (return-from lint-generic-definition))
  (multiple-value-bind (required valid) (lint-generic-parameters (second args))
    (let ((seen nil))
      (loop for option in (cddr args)
            for parts = (lint-list-items option) for site = (first parts)
            for key = (class-option-key site) do
        (cond
          ((eq key :method) (lint-method-definition parts site))
          ((eq (standard-token site) 'declare)
           ;; Several DECLARE options are legal and implementations may
           ;; support additional declarations and optimization qualities.
           (loop for spec in (cdr parts)
                 for id = (first (lint-list-items spec))
                 when (member (standard-token id) '(special ftype function inline notinline declaration)) do
             (lint-finding id "invalid-generic" "This declaration is not permitted in DEFGENERIC.")))
          ((member key seen)
           (lint-finding site "invalid-generic" "This option can appear only once per generic function."))
          ((member key '(:method-class :generic-function-class :documentation :argument-precedence-order
                         :method-combination))
           (push key seen)
           (when (and valid (eq key :argument-precedence-order))
             (lint-precedence-order site (cdr parts) required))))))))
