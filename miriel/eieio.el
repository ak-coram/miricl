;;; Core EIEIO using miricl classes and generic functions.  -*- lexical-binding: t; -*-

(require 'cl-generic)
(miriel--install-eieio)

(defmacro defclass (name parents slots &rest options)
  "Define class NAME inheriting PARENTS, its constructor and slot methods."
  (when (stringp (car options)) (push :documentation options))
  (setq slots (mapcar (lambda (item) (if (consp item) item (list item))) slots))
  (let ((predicate (intern (concat (symbol-name name) "-p")))
        initializers accessors)
    (dolist (item slots)
      (let* ((slot (car item)) (keys (cdr item))
             (init (plist-member keys :initform))
             (get (plist-get keys :accessor))
             (reader (plist-get keys :reader))
             (writer (plist-get keys :writer)))
        ;; Compile the initializer in the defining environment.  CLOS only
        ;; calls it if the constructor didn't supply a value for the slot.
        (push (and init `(lambda () ,(cadr init))) initializers)
        (when get
          (push `(cl-defmethod ,get ((this ,name)) (slot-value this ',slot))
                accessors)
          (push `(cl-defmethod (setf ,get) (value (this ,name))
                   (eieio-oset this ',slot value))
                accessors))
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
       ,@(nreverse accessors)
       (defun ,name (&rest args) (apply #'make-instance ',name args)))))

(defalias 'set-slot-value #'eieio-oset)
(defalias 'eieio-oref #'slot-value)
(defmacro oref (object slot) `(slot-value ,object ',slot))
(defmacro oset (object slot value) `(eieio-oset ,object ',slot ,value))
(defmacro oref-default (class slot) `(eieio-oref-default ,class ',slot))
(defmacro oset-default (class slot value) `(eieio-oset-default ,class ',slot ,value))

(defclass eieio-default-superclass () () "Root of EIEIO classes.")

(cl-defgeneric make-instance (class &rest initargs)
  "Create an instance of CLASS, passing INITARGS to its initializer."
  (let ((object (miriel--allocate-instance class)))
    (initialize-instance object initargs)
    object))

(cl-defgeneric initialize-instance (object &optional slots)
  "Initialize OBJECT with explicit SLOTS and defaults.")
(cl-defmethod initialize-instance ((object eieio-default-superclass) &optional slots)
  (miriel--initialize-instance object slots t))

(cl-defgeneric shared-initialize (object slots)
  "Update OBJECT from SLOTS.")
(cl-defmethod shared-initialize ((object eieio-default-superclass) slots)
  (miriel--initialize-instance object slots nil))

(provide 'eieio)
