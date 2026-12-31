;;; Core EIEIO using miricl classes and generic functions.  -*- lexical-binding: t; -*-

(require 'cl-generic)
(miriel--install-eieio)

(defvar eieio-backward-compatibility 'warn)
(define-error 'invalid-slot-name "Invalid slot name")
(define-error 'invalid-slot-type "Invalid slot type")
(define-error 'unbound-slot "Unbound slot")
(define-error 'eieio-read-only "Read-only slot")

(defun miriel--checked-groups (groups)
  (unless (proper-list-p groups)
    (signal 'invalid-slot-type (list :group groups)))
  groups)

;; Only assemble descriptors here.  The CLOS definition validates the
;; defaults and owns the compiled initializers, instances and shared slots.
(defun miriel--class-description (name parents slots options &optional pending)
  (let ((class (eieio--class-make name))
        (eieio-skip-typecheck t)
        (groups nil))
    (setf (eieio--class-parents class) parents)
    (unless pending
      (dolist (parent parents)
        (dolist (group (miriel--checked-groups (eieio--class-option parent :custom-groups)))
          (cl-pushnew group groups)))
      (eieio-copy-parents-into-subclass class)
      (dolist (spec slots)
        (let* ((keys (cdr spec))
               (init (plist-member keys :initform))
               (label (plist-get keys :label))
               (protection (plist-get keys :protection))
               (props nil))
          (when (and label (not (stringp label)))
            (signal 'invalid-slot-type (list :label label)))
          (cond ((memq protection '(nil public :public)))
                ((memq protection '(protected :protected)) (push (cons :protection 'protected) props))
                ((memq protection '(private :private)) (push (cons :protection 'private) props))
                (t (signal 'invalid-slot-type (list :protection protection))))
          (dolist (key '(:printer :group :label :custom :documentation))
            (let ((value (plist-get keys key)))
              (when (eq key :group)
                (cond ((and (null value) (plist-get keys :custom)) (setq value (list 'default)))
                      ((not (listp value)) (setq value (list value))))
                (dolist (item (miriel--checked-groups value))
                  (unless (symbolp item) (signal 'invalid-slot-type (list :group item)))
                  (cl-pushnew item groups)))
              (when value (push (cons key value) props))))
          (eieio--add-new-slot
           class (cl--make-slot-descriptor
                  (car spec) (if init (cadr init) eieio--unbound-form)
                  (or (plist-get keys :type) t) props)
           (plist-get keys :initarg) (plist-get keys :allocation) t)))
      (let ((vector (vconcat (nreverse (eieio--class-slots class))))
            (index (make-hash-table :test 'eq))
            (custom (miriel--checked-groups (plist-get options :custom-groups))))
        (dotimes (i (length vector))
          (puthash (cl--slot-descriptor-name (aref vector i)) (1+ i) index))
        (dolist (group groups) (cl-pushnew group custom))
        (setf (eieio--class-slots class) vector
              (eieio--class-index-table class) index
              (eieio--class-class-slots class) (vconcat (eieio--class-class-slots class))
              (eieio--class-initarg-tuples class) (nreverse (eieio--class-initarg-tuples class))
              (eieio--class-docstring class) (plist-get options :documentation)
              (eieio--class-options class) (plist-put options :custom-groups custom)))
      (when (and (null parents) (cl--find-class 'record))
        (setf (eieio--class-parents class) (list (cl--find-class 'record)))))
    class))

(defun miriel--publish-class (class prototype)
  ;; Preserve references across both autoload completion and redefinition.
  (let* ((name (eieio--class-name class))
         (old (find-class name)))
    (when prototype
      (setf (eieio--class-default-object-cache class) prototype)
      (dolist (parent (eieio--class-parents class))
        (when (eieio--class-p parent)
          (cl-pushnew name (eieio--class-children parent)))))
    (when old
      (setf (eieio--class-children class) (eieio--class-children old))
      (dotimes (i (1- (length class)))
        (aset old (1+ i) (aref class (1+ i))))
      (setq class old))
    (put name 'cl--class class)))

(defun miriel--describe-slot-default (class slot value)
  ;; The index includes the type tag at position zero.
  (let ((index (gethash slot (eieio--class-index-table class))))
    (setf (cl--slot-descriptor-initform
           (aref (eieio--class-slots class) (1- index)))
          (macroexp-quote value))))

(defmacro defclass (name parents slots &rest options)
  "Define class NAME inheriting PARENTS, its constructor and slot methods."
  (when (stringp (car options)) (push :documentation options))
  (setq slots (mapcar (lambda (item) (if (consp item) item (list item))) slots))
  (let ((predicate (intern (concat (symbol-name name) "-p")))
        (child (intern (concat (symbol-name name) "--eieio-childp")))
        initializers accessors)
    (dolist (item slots)
      (let* ((slot (car item)) (keys (cdr item))
             (init (plist-member keys :initform))
             (get (plist-get keys :accessor))
             (reader (plist-get keys :reader))
             (writer (plist-get keys :writer)))
        ;; Later forms can refer to these slots before the class is loaded.
        (cl-pushnew slot eieio--known-slot-names)
        (when (eq (plist-get keys :allocation) :class)
          (cl-pushnew slot eieio--known-class-slot-names))
        ;; Compile the initializer in the defining environment.  CLOS only
        ;; calls it if the constructor didn't supply a value for the slot.
        (push (and init `(lambda () ,(cadr init))) initializers)
        (when get
          (push `(cl-defmethod ,get ((this ,name)) (slot-value this ',slot))
                accessors)
          (push `(cl-defmethod (setf ,get) (value (this ,name))
                   (eieio-oset this ',slot value))
                accessors)
          (when (and eieio-backward-compatibility (eq (plist-get keys :allocation) :class))
            (push `(cl-defmethod ,get ((this (subclass ,name)))
                     (when (eq eieio-backward-compatibility 'warn)
                       (message "Use of obsolete method %S on %S" ',get '(subclass ,name)))
                     (when (slot-boundp this ',slot)
                       (eieio-oref-default this ',slot)))
                  accessors)))
        (when reader
          (push `(cl-defmethod ,reader ((this ,name)) (slot-value this ',slot))
                accessors))
        (when writer
          (push `(cl-defmethod ,writer ((this ,name) value)
                   (eieio-oset this ',slot value))
                accessors))))
    `(progn
       (miriel--defclass ',name ',parents ',slots ',options
                         (list ,@(nreverse initializers)))
       (defun ,predicate (object)
         (and (eieio-object-p object) (same-class-p object ',name)))
       (defun ,child (object)
         (and (eieio-object-p object) (object-of-class-p object ',name)))
       (eval-and-compile (put ',name 'cl-deftype-satisfies ',child))
       (when eieio-backward-compatibility
         (defalias ',(intern (concat (symbol-name name) "-child-p")) #',child))
       ,@(nreverse accessors)
       (defun ,name (&rest args) (apply #'make-instance ',name args)))))

(defalias 'set-slot-value #'eieio-oset)
(defalias 'eieio-oref #'slot-value)
(defmacro oref (object slot) `(slot-value ,object ',slot))
(defmacro oset (object slot value) `(eieio-oset ,object ',slot ,value))
(defmacro oref-default (class slot) `(eieio-oref-default ,class ',slot))
(defmacro oset-default (class slot value) `(eieio-oset-default ,class ',slot ,value))

;; The standalone setf expander in boot.el already handles these places.
(static-when (featurep 'gv)
  (gv-define-simple-setter slot-value eieio-oset)
  (gv-define-simple-setter eieio-oref eieio-oset)
  (gv-define-simple-setter eieio-oref-default eieio-oset-default))

(defmacro eieio-class-parent (class) `(car (eieio-class-parents ,class)))
(defun class-abstract-p (class) (class-option class :abstract))
(defalias 'eieio-slot-descriptor-name #'cl--slot-descriptor-name)
(defun eieio-class-slots (class)
  (mapcar #'identity (eieio--class-slots (find-class class t))))
(defun eieio-class-children (class)
  (eieio--class-children (find-class class t)))
(defun eieio-class-parents (class)
  (let ((parents (eieio--class-parents (eieio--full-class-object class))))
    (unless (and (null (cdr parents))
                 (eq (car parents) (cl--find-class 'eieio-default-superclass)))
      parents)))

(defun object-assoc (key slot objects)
  "Return the first object with SLOT equal to KEY, skipping unreadable slots."
  (cl-find-if (lambda (object) (ignore-errors (equal key (eieio-oref object slot)))) objects))

(defclass eieio-default-superclass () () "Root of EIEIO classes.")

(cl-defgeneric make-instance (class &rest initargs)
  "Create an instance of CLASS, passing INITARGS to its initializer.")
(defalias 'constructor #'make-instance)
(cl-defmethod make-instance ((class (subclass eieio-default-superclass)) &rest initargs)
  (let ((object (miriel--allocate-instance class)))
    (when (and eieio-backward-compatibility initargs
               (or (stringp (car initargs)) (null (car initargs))))
      (pop initargs))
    (initialize-instance object initargs)
    ;; Initializers see the class descriptor even for legacy instances.
    (when eieio-backward-compatibility (aset object 0 class))
    object))

(cl-defgeneric initialize-instance (object &optional slots)
  "Initialize OBJECT with explicit SLOTS and defaults.")
(cl-defmethod initialize-instance ((object eieio-default-superclass) &optional slots)
  (miriel--initialize-instance object slots t)
  (shared-initialize object slots))

(cl-defgeneric shared-initialize (object slots)
  "Update OBJECT from SLOTS.")
(cl-defmethod shared-initialize ((object eieio-default-superclass) slots)
  (miriel--initialize-instance object slots nil))

(cl-defgeneric clone (object &rest args)
  "Make a shallow copy of OBJECT and apply ARGS to the copy.")
(cl-defmethod clone ((object eieio-default-superclass) &rest args)
  (let ((copy (copy-sequence object)))
    (when (and eieio-backward-compatibility args
               (or (stringp (car args)) (null (car args))))
      (pop args))
    (when args (shared-initialize copy args))
    copy))

;; The optional name table is used by eieio-base's legacy name writer.
;; Standalone WASI has no weak tables and does not ship that writer.
(defvar eieio--object-names
  (and (js-available-p) (make-hash-table :test 'eq :weakness 'key)))
(cl-defgeneric eieio-object-name-string (object)
  "Return the name used for OBJECT in printed representations."
  (or (and eieio--object-names (gethash object eieio--object-names))
      (format "%x" (sxhash-eq object))))

(defun eieio-object-name (object &optional extra)
  (format "#<%s %s%s>" (eieio-object-class object)
          (eieio-object-name-string object)
          (cond ((null extra) "")
                ((listp extra) (concat " " (mapconcat #'identity extra " ")))
                (t extra))))

(cl-defgeneric slot-missing (object name _operation &optional _value)
  "Handle a reference to an unknown slot of OBJECT."
  (signal 'invalid-slot-name
          (list (if (eieio-object-p object) (eieio-object-name object) object) name)))
(cl-defgeneric slot-unbound (object class name operation)
  "Handle a read of an unbound instance slot.")
(cl-defmethod slot-unbound ((object eieio-default-superclass) class name operation)
  (signal 'unbound-slot
          (list (eieio-class-name class) (eieio-object-name object) name operation)))

(provide 'eieio-core)
(provide 'eieio)
