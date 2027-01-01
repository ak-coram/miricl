;;;; Elisp records. A CLOS class per named record enables cl-defmethod
;;;; specialization, including :include. The indexed contents are guest data.
(in-package #:miriel)

(defclass el-record-instance () ((components :initarg :components)))
(defvar *el-structures* (make-hash-table :test 'eq))

(defun el-record-p (object)
  (and (not (or (symbolp object) (numberp object) (consp object) (vectorp object)))
       (or (typep object 'el-record-instance) (not (null (el-object-class object nil))))))

;; GNU cl-defstruct and oclosure-define install cl--class descriptors.
;; Mirror their parent relations in CLOS once, retaining the indexed
;; record data and the actual function as the arguments of the method.
(defvar *el-oclosure-classes* (make-hash-table :test 'eq))

(defun el-descriptor-class (name tag table base &optional path)
  (or (gethash name table)
      (let ((desc (and (symbolp name) (el-get name (el-intern "cl--class")))))
        (when (and (typep desc 'el-record-instance)
                   (> (el-record-length desc) 3)
                   (eq tag (el-record-type desc))
                   (eq name (el-record-aref desc 1)))
          (when (member name path) (el-error "Circular class hierarchy at ~A" name))
          (let ((parents (el-record-aref desc 3)) supers)
            (el-list-length parents)
            (dolist (parent parents)
              (when (and (typep parent 'el-record-instance) (eq tag (el-record-type parent)))
                (let ((class (el-descriptor-class (el-check-symbol (el-record-aref parent 1))
                                                  tag table base (cons name path))))
                  (when class (pushnew class supers)))))
            (setf (gethash name table)
                  (miricl-mop:ensure-class (gensym (el-symbol-name name))
                                           :direct-superclasses (or (nreverse supers)
                                                                    (list (find-class base))))))))))

(defun el-structure-class (type)
  (or (gethash type *el-structure-classes*)
      (el-descriptor-class type (el-intern "cl-structure-class") *el-structure-classes*
                           'el-record-instance)))

(defun el-oclosure-class (type)
  (el-descriptor-class type (el-intern "oclosure--class") *el-oclosure-classes* 'standard-object))

(defun el-record-class (type)
  (or (el-structure-class type) (find-class 'el-record-instance)))

(defun el-record (type &rest fields)
  (make-instance (el-record-class type) :components (coerce (cons type fields) 'vector)))

(defun el-record-components (object)
  (if (typep object 'el-record-instance) (slot-value object 'components)
      (let* ((class (el-object-class object))
             (slots (el-class-slots class))
             (result (make-array (1+ (length slots)))))
        (setf (aref result 0) (slot-value object 'record-tag))
        (loop for slot in slots for i from 1
              for key = (miricl-mop:slot-definition-name slot) do
          (setf (aref result i)
                (if (slot-boundp object key) (slot-value object key)
                    (el-value (el-intern "eieio--unbound")))))
        result)))

(defun el-record-length (object) (length (el-record-components object)))

(defun el-record-type (object)
  (if (typep object 'el-record-instance) (aref (slot-value object 'components) 0)
      (el-object-name object)))

(defun el-record-index (object index)
  (unless (integerp index) (el-wrong-type "integerp" index))
  (let ((data (el-record-components object)))
    (unless (and (<= 0 index) (< index (length data)))
      (el-signal "args-out-of-range" (list object index)))
    data))

(defun el-record-aref (object index) (aref (el-record-index object index) index))

(defun el-record-aset (object index value)
  (let ((data (el-record-index object index)))
    (cond
      ((typep object 'el-record-instance)
       (when (and (zerop index) (not (eq (class-of object) (el-record-class value))))
         (change-class object (el-record-class value)))
       (setf (aref data index) value))
      ((zerop index)
       ;; A symbol and its descriptor both name the same CLOS layout.
       (unless (eq (class-of object) (el-class value nil))
         (el-error "Cannot change an EIEIO class tag to a different class"))
       (setf (slot-value object 'record-tag) value))
      (t
       (let ((slot (nth (1- index) (el-class-slots (class-of object)))))
         (el-slot-set object (miricl-mop:slot-definition-name slot) value))))))

(defun el-record-copy (object)
  (if (typep object 'el-record-instance)
      (make-instance (class-of object) :components (copy-seq (slot-value object 'components)))
      (let* ((class (el-object-class object))
             (copy (el-allocate-object class (slot-value object 'record-tag))))
        (dolist (slot (el-class-slots class))
          (let ((key (miricl-mop:slot-definition-name slot)))
            (when (slot-boundp object key) (setf (slot-value copy key) (slot-value object key)))))
        copy)))

(el-primitives ("record" (type &rest fields) el-record)
               ("recordp" (object) el-record-p))

(def-el "make-record" (type length value)
  (unless (typep length '(integer 0 *)) (el-wrong-type "natnump" length))
  (let ((data (make-array (1+ length) :initial-element value)))
    (setf (aref data 0) type)
    (make-instance (el-record-class type) :components data)))

;; Layouts hold (representation parent slot-descriptors). All three values
;; are reconstructed from checked syntax at definition time. Copies exposed
;; to Elisp never share a mutable spine with these tables.
(defun el-structure (name)
  (or (gethash (el-check-symbol name) *el-structures*)
      (el-error "Unknown structure ~A" name)))

(defun el-struct-field (field)
  (let ((desc (if (consp field) field (list field))))
    (el-list-length desc)
    (let ((key (el-writable-symbol (first desc))))
      (when (or (eq key (el-intern "cl-tag-slot")) (eq key (el-intern "cl-skip-slot")))
        (el-error "Reserved slot name ~A" key))
      (el-check-options (cddr desc))
      (if (cdr desc) (copy-list desc) (list key nil)))))

(defun el-check-argument-tree (args)
  ;; The GNU argument parser recursively destructures sublists. A proper
  ;; outer list can still contain a cycle through a nested CAR. Shared
  ;; subtrees and dotted rest parameters are fine.
  (let ((state (make-hash-table :test 'eq)) (todo (list (cons args nil))))
    (loop while todo for task = (pop todo) for node = (car task)
          when (consp node) do
      (cond ((cdr task) (setf (gethash node state) :done))
            ((eq (gethash node state) :visiting) (el-signal "circular-list" (list args)))
            ((not (gethash node state))
             (setf (gethash node state) :visiting)
             (push (cons node t) todo)
             (push (cons (cdr node) nil) todo)
             (push (cons (car node) nil) todo)))))
  args)

(def-el "miriel--check-arguments" (args) (el-check-argument-tree args))

(defun el-struct-layout (name options fields)
  (el-writable-symbol name)
  (when (or (el-class name nil)
            (member (el-symbol-name name)
                    '("integer" "symbol" "list" "cons" "number" "float" "string" "hash-table"
                      "vector" "sequence" "function" "record" "array" "null" "bool-vector")
                    :test #'equal))
    (el-wrong-type "cl-struct-name-p" name))
  (el-list-length fields)
  (el-list-length options)
  (let ((included nil))
    (dolist (entry options)
      (unless (and (consp entry) (el-keyword-p (car entry))) (el-error "Bad structure option"))
      (let ((key (el-symbol-name (car entry))))
        (cond
          ((equal key ":constructor")
           (el-arity entry 0 3)
           (when (second entry) (el-writable-symbol (second entry)))
           (when (cddr entry) (el-check-argument-tree (third entry))))
          ((equal key ":include")
           (el-arity entry 1)
           (el-writable-symbol (second entry))
           (when included (el-error "Multiple :include options"))
           (setq included t))
          ((equal key ":type")
           (el-arity entry 1 1)
           (unless (member (second entry) (list (el-intern "vector") (el-intern "list")))
             (el-error "Invalid representation for ~A" name)))
          ((equal key ":initial-offset") (el-arity entry 1 1))
          ((member key '(":predicate" ":copier" ":conc-name") :test #'equal)
           (el-arity entry 0 1)
           (when (second entry) (el-writable-symbol (second entry))))
          ((member key '(":named" ":noinline") :test #'equal) (el-arity entry 0 0))
          ((equal key ":print-function") (el-arity entry 0 1))
          (t (el-error "Unknown structure option ~A" key))))))
  (let* ((record (el-intern "record"))
         (include (cdr (assoc (el-intern ":include") options)))
         (parent (first include)) (base (and parent (el-structure parent)))
         (type (or (second (assoc (el-intern ":type") options)) (first base) record))
         (offset (or (second (assoc (el-intern ":initial-offset") options)) 0))
         (tag (el-intern "cl-tag-slot")) (skip (el-intern "cl-skip-slot"))
         (slots (mapcar #'copy-list (third base))))
    (unless (and (or (eq type record) (eq type (el-intern "list")) (eq type (el-intern "vector")))
                 (or (not base) (eq (first base) type)))
      (el-error "Invalid representation for ~A" name))
    (loop for ancestor = parent then (second (el-structure ancestor)) while ancestor do
      (when (eq ancestor name) (el-error "Circular :include for ~A" name)))
    (unless (typep offset '(integer 0 *)) (el-wrong-type "natnump" offset))
    (dolist (override (rest include))
      (let* ((desc (el-struct-field override)) (inherited (assoc (first desc) slots)))
        (unless inherited (el-error "Missing inherited slot ~A" (first desc)))
        (setf (cdr inherited) (cdr desc))))
    (when (and (null parent) (eq type record)) (push (list tag) slots))
    (setq slots (append slots (make-list offset :initial-element (list skip nil))))
    (when (and (not (eq type record)) (not (assoc tag slots))
               (assoc (el-intern ":named") options))
      (setq slots (append slots (list (list tag nil)))))
    (setq slots (nreverse slots))
    (dolist (field fields)
      (let ((desc (el-struct-field field)))
        (when (assoc (first desc) slots) (el-error "Duplicate slot ~A" (first desc)))
        (push desc slots)))
    (list type parent (nreverse slots))))

(def-el "miriel--structure-description" (name options fields)
  (el-struct-layout name options fields))

(def-el "miriel--define-struct" (name options fields)
  (let* ((layout (el-struct-layout name options fields))
         (parent (second layout)) (old (gethash name *el-structure-classes*)))
    (if (eq (first layout) (el-intern "record"))
        (setf (gethash name *el-structure-classes*)
              (miricl-mop:ensure-class (if old (class-name old) (gensym (el-symbol-name name)))
                                       :direct-superclasses (list (el-record-class parent))))
        (remhash name *el-structure-classes*))
    (setf (gethash name *el-structures*) layout)
    name))

(defun el-struct-p (name object)
  (let* ((layout (el-structure name)) (type (first layout))
         (index (position (el-intern "cl-tag-slot") (third layout) :key #'first))
         (tag (cond
                ((eq type (el-intern "record"))
                 (and (typep object 'el-record-instance) (el-record-type object)))
                ((not index) nil)
                ((eq type (el-intern "list"))
                 (and (listp object) (< index (el-list-length object)) (nth index object)))
                (t (and (vectorp object) (not (stringp object)) (< index (length object))
                        (aref object index))))))
    (loop for current = tag then (second (gethash current *el-structures*))
          while current thereis (eq current name))))

(defun el-struct-offset (name key)
  (or (position (el-check-symbol key) (third (el-structure name)) :key #'first)
      (el-error "No slot ~A in ~A" key name)))

(defun el-struct-access (name key object)
  (let* ((slots (third (el-structure name))) (index (el-struct-offset name key)))
    (when (and (assoc (el-intern "cl-tag-slot") slots) (not (el-struct-p name object)))
      (el-wrong-type (el-symbol-name name) object))
    index))

(defun el-struct-value (name key object)
  (let ((index (el-struct-access name key object)))
    (if (eq (first (el-structure name)) (el-intern "list"))
        (progn (el-list-length object) (nth index object))
        (el-aref object index))))

(defun el-struct-set (name key object value)
  (let* ((index (el-struct-access name key object))
         (desc (nth index (third (el-structure name)))))
    (when (el-class-option ":read-only" (cddr desc)) (el-error "Read-only slot ~A" key))
    (if (eq (first (el-structure name)) (el-intern "list"))
        (progn (el-list-length object) (setf (nth index object) value))
        (el-aset object index value))))

(defun el-nonclass-slot (object name &optional (value nil writep))
  ;; Both versions of cl-defstruct describe record slots in index order,
  ;; including a tag at index zero.  GNU gv uses EIEIO's own errors.
  (when (and (functionp object) (el-fboundp (el-intern "oclosure-type"))
             (el-funcall (el-intern "oclosure-type") object))
    (return-from el-nonclass-slot
      (if writep (el-funcall (el-intern "oclosure--set-slot-value") object name value)
          (el-funcall (el-intern "oclosure--slot-value") object name))))
  (let* ((type (and (el-record-object-p object) (el-record-type object)))
         (layout (gethash type *el-structures*))
         (slots (cond ((and layout (eq (first layout) (el-intern "record"))) (third layout))
                      ((and type (el-fboundp (el-intern "cl-struct-p"))
                            (el-funcall (el-intern "cl-struct-p") object))
                       (el-funcall (el-intern "cl-struct-slot-info") type))
                      (t (el-wrong-type "eieio-object-p" object)))))
    (el-list-length slots)
    (let ((index (position name slots :key #'car :start 1)))
      (unless index
        (return-from el-nonclass-slot
          (if writep (el-funcall (el-intern "slot-missing") object name (el-intern "oset") value)
              (el-funcall (el-intern "slot-missing") object name (el-intern "oref")))))
      (if (not writep) (el-aref object index)
          (let ((options (cddr (nth index slots))))
            (unless (el-value (el-intern "eieio-skip-typecheck"))
              (el-check-slot-value type name (or (el-class-option ":type" options) t) value)
              (when (el-class-option ":read-only" options)
                (el-signal "eieio-read-only" (list type name))))
            (el-aset object index value))))))

(el-primitives
 ("miriel--struct-p" (name object) el-struct-p)
 ("cl-struct-slot-offset" (struct-type slot-name) el-struct-offset)
 ("cl-struct-slot-value" (struct-type slot-name inst) el-struct-value)
 ("miriel--struct-set" (struct-type slot-name inst value) el-struct-set))

(def-el "cl-struct-slot-info" (struct-type)
  (mapcar #'copy-list (third (el-structure struct-type))))

(def-el "cl-struct-sequence-type" (struct-type)
  (first (gethash (el-check-symbol struct-type) *el-structures*)))

(def-el "miriel--deftype" (name expander)
  (unless (functionp expander) (el-wrong-type "functionp" expander))
  (el-put (el-writable-symbol name) (el-intern-literal "cl-deftype-handler") expander)
  name)

(defun el-bootstrap-structures ()
  (el-library-definitions
   "/miriel/upstream/lisp/emacs-lisp/cl-macs.el"
   '("cl--lambda-list-keywords" "cl--bind-block" "cl--bind-defs" "cl--bind-enquote"
     "cl--bind-lets" "cl--bind-forms" "cl--do-&aux" "cl--do-arglist" "cl--arglist-args"
     "cl-destructuring-bind" "cl-typecase" "cl-etypecase"))
  (el-load "/miriel/struct.el" nil t))
