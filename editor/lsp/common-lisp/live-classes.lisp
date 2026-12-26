;;;; Completion hints from the running image. FIND-CLASS can materialize
;;;; a lazy condition class, and even MOP readers can dispatch to user code.
(in-package #:miricl-lsp)

;; Resolve private bootstrap identities once, as in editor/contrib.lisp.
;; Keep only the primitive bindings. Class and function definitions are live.
(defun class-query (name &optional indicator)
  (when (fboundp 'miricl-compiler::compiler-primitive)
    (ignore-errors
      (let ((key (miricl-compiler::compiler-primitive 10 1 name)))
        (if indicator key (when (and key (fboundp key)) (symbol-function key)))))))

(defvar *live-tag* (class-query "%%TAG"))
(defvar *live-raw-class* (class-query "%%RAW-CLASS"))
(defvar *live-named-class* (class-query "%%NAMED-CLASS"))
(defvar *live-property* (class-query "%GET"))
(defvar *typed-structure-key* (class-query "%TYPED-STRUCTURE" t))

(defun live-symbol-id (symbol)
  (when (and symbol (symbolp symbol))
    (let* ((package (symbol-package symbol)) (owner (and package (package-name package)))
           (name (symbol-name symbol)))
      (when (and owner (< 0 (length owner) 1024) (< 0 (length name) 1024))
        (cons owner name)))))

(defun live-function-id (name)
  (let* ((setter (and (consp name) (eq (car name) 'setf) (consp (cdr name)) (null (cddr name))))
         (id (live-symbol-id (if setter (second name) name))))
    (when (and id (fboundp name))
      (if setter (cons (car id) (concatenate 'string "(SETF " (cdr id) ")")) id))))

(defun live-typed-structure (symbol)
  ;; A DEFSTRUCT with :TYPE has a descriptor on the symbol, but no class.
  ;; Bound the search even if the user's property list is circular.
  (when *typed-structure-key*
    (loop with tail = (symbol-plist symbol) repeat (or (ignore-errors (list-length tail)) 0)
          while (and (consp tail) (consp (cdr tail)))
          when (eq (first tail) *typed-structure-key*) return (second tail)
          do (setf tail (cddr tail)))))

(defun live-value-class-id (symbol)
  ;; Read only the header of a currently bound instance. The condition
  ;; header contains its name, while an ordinary instance carries a class.
  (when (and *live-tag* *live-raw-class* *live-named-class* *live-property*
             symbol (boundp symbol))
    (ignore-errors
      (let ((value (symbol-value symbol)))
        (case (funcall *live-tag* value)
          (17 (live-symbol-id (funcall *live-raw-class* value)))
          (23 (let* ((class (funcall *live-raw-class* value))
                     (name (and class (funcall *live-property* class :name))))
                (when (and name (symbolp name) (eq class (funcall *live-named-class* name)))
                  (live-symbol-id name)))))))))

(defun live-record-kind (record typed)
  ;; A custom metaclass can compute different answers to every query.
  (when (and record (= 23 (funcall *live-tag* record)))
    (let ((meta (funcall *live-raw-class* record)))
      (cond ((null meta) nil)
            (typed (when (eq meta (funcall *live-named-class* 'standard-object)) :structure))
            ((eq meta (funcall *live-named-class* 'structure-class)) :structure)
            ((eq meta (funcall *live-named-class* 'standard-class))
             (if (funcall *live-property* record :condition) :condition :class))))))

(defun live-shape (id)
  (unless (and id *live-tag* *live-raw-class* *live-named-class* *live-property*)
    (return-from live-shape))
  (ignore-errors
    (let* ((package (source-package (car id)))
           (symbol (and package (find-symbol (cdr id) package)))
           (home (and symbol (eq (symbol-package symbol) package)))
           (class (and home (funcall *live-named-class* symbol)))
           (record (or class (and home (live-typed-structure symbol))))
           (kind (live-record-kind record (not class)))
           (slot-class (funcall *live-named-class* 'miricl-mop:standard-effective-slot-definition))
           (slots nil) (initargs nil) (readers nil) (writers nil)
           (constructors nil) (factories nil) (helpers nil))
      (unless (and kind slot-class (equal id (live-symbol-id symbol))
                   (eq symbol (funcall *live-property* record :name))
                   (funcall *live-property* record :finalized)
                   (not (funcall *live-property* record :finalizing)))
        (return-from live-shape))
      (labels ((checked (items)
                 (unless (list-length items) (return-from live-shape))
                 items)
               (collect-ids (items result functions)
                 (loop for tail on (checked items) do
                   (let* ((item (first tail))
                          (key (if functions (live-function-id item) (live-symbol-id item))))
                     (when key (push key result))))
                 result))
        ;; The effective slot metadata already includes inherited names,
        ;; initargs and accessor bindings. Never ask for a slot's value.
        (loop for items on (checked (funcall *live-property* record :slots)) do
          (let ((slot (first items)))
            (unless (and (= 23 (funcall *live-tag* slot)) (eq slot-class (funcall *live-raw-class* slot)))
              (return-from live-shape))
            (let ((key (live-symbol-id (funcall *live-property* slot :name))))
              (when key (push key slots)))
            (setf initargs (collect-ids (funcall *live-property* slot :initargs) initargs nil)
                  readers (collect-ids (funcall *live-property* slot :readers) readers t)
                  writers (collect-ids (funcall *live-property* slot :writers) writers t))))
        (loop for items on (checked (funcall *live-property* record :default-initargs)) do
          (let* ((entry (first items)) (key (and (consp entry) (live-symbol-id (first entry)))))
            (when key (push key initargs))))
        (when (eq kind :structure)
          ;; Only the reader constructor is known to take slot keywords.
          ;; Other factories may have arbitrary BOA lambda lists.
          (let ((functions (funcall *live-property* record :struct-functions))
                (constructor (funcall *live-property* record :struct-reader-constructor)))
            (when (and (consp functions) (consp (cdr functions)))
              (setf helpers (collect-ids (list (first functions) (second functions)) nil t)
                    factories (collect-ids (cddr functions) nil t))
              (let ((key (live-symbol-id constructor)))
                (when (member key factories :test #'equal) (push key constructors)))))
          (loop for items on (checked (funcall *live-property* record :struct-accessors)) do
            (let* ((name (first items)) (reader (live-function-id name))
                   (writer (and reader (live-function-id (list 'setf name)))))
              (when reader (push reader readers))
              (when writer (push writer writers)))))
        (make-shape :id id :kind kind :slots slots :initargs initargs :readers readers :writers writers
                    :constructors constructors :factories factories :helpers helpers :complete nil)))))

(defun live-constructor-shape (id)
  ;; Use MAKE- only to locate a candidate. Confirm the constructor in
  ;; the descriptor and suppress ordinary compiled replacement bindings.
  (when (and id (< 5 (length (cdr id)) 1024) (eql 0 (search "MAKE-" (cdr id))))
    (let* ((shape (live-shape (cons (car id) (subseq (cdr id) 5))))
           (constructor (and shape (member id (shape-constructors shape) :test #'equal)
                             (installed-operator (car id) (cdr id)))))
      (when (and constructor (not (macro-function constructor))
                 (eql 0 (ignore-errors (miricl-compiler::compiler-primitive 19 constructor))))
        shape))))
