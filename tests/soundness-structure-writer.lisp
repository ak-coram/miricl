(in-package #:cl-user)

(defvar *structure-write-hook* nil)
(defun soundness-slot-integer-p (value)
  (when *structure-write-hook* (funcall *structure-write-hook*))
  (integerp value))

(defstruct (soundness-write (:constructor make-soundness-write (other &aux checked)))
  other (checked 0 :type (satisfies soundness-slot-integer-p)))

(let ((object (make-soundness-write :same)) (control (make-soundness-write :same))
      (observed nil))
  (assert (not (slot-boundp object 'checked)))
  (assert (handler-case (progn (setf (soundness-write-checked object) :invalid) nil)
            (type-error () (not (slot-boundp object 'checked)))))
  (setf (soundness-write-checked control) 67)
  ;; The predicate materializes the previously absent slot before the
  ;; generated writer commits. The completed objects have equal slot values.
  (let ((*structure-write-hook*
          (lambda ()
            (let ((*structure-write-hook* nil))
              (setf (soundness-write-checked object) 12)
              (setq observed (soundness-write-checked object))))))
    (setf (soundness-write-checked object) 67))
  (assert (eql observed 12))
  (assert (eql (soundness-write-checked object) 67))
  (assert (equalp object control)))

(defstruct soundness-write-parent checked)
(defstruct (soundness-write-child
            (:include soundness-write-parent
                      (checked 0 :type (satisfies soundness-slot-integer-p)))))

;; A valid inherited write must not justify using a later malformed layout.
;; The matching slot precedes the cycle. Check that the failed write did
;; not reach storage, then reuse the very same compiled writer.
(defstruct (soundness-write-narrow
            (:include soundness-write-parent (checked 0 :type fixnum))))
(let* ((object (make-soundness-write-narrow))
       (write (miricl-compiler:compile-native
               '(lambda (x value) (setf (soundness-write-parent-checked x) value))))
       (get (symbol-function (miricl-compiler::compiler-primitive 10 1 "%GET")))
       (slots (funcall get (class-of object) :slots))
       (tail (last slots)))
  (dotimes (i 3) (funcall write object i))
  (assert (unwind-protect
              (progn (setf (cdr tail) slots)
                     (handler-case (progn (funcall write object 42) nil)
                       (type-error (condition) (eq slots (type-error-datum condition)))))
            (setf (cdr tail) nil)))
  (assert (eql (soundness-write-narrow-checked object) 2))
  (assert (eql (funcall write object 17) 17))
  (assert (eql (soundness-write-narrow-checked object) 17)))

;; Keep a foreign string in the effective slot while explicitly supplying
;; the value. Neither the constructor nor the inherited writer needs to
;; evaluate this initform, but both must reject malformed slot metadata.
(defun soundness-structure-metadata-fixture (text)
  (let* ((slot (car (miricl-mop:class-slots (find-class 'soundness-write-narrow))))
         (raw (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%RAW-SLOTS")))
         (properties (funcall raw slot))
         (cell (cdr (member :initform properties)))
         (old (car cell))
         (write (miricl-compiler:compile-native
                 '(lambda (x value) (setf (soundness-write-parent-checked x) value)))))
    (setf (car cell) text)
    (assert (eq text (getf (funcall raw slot) :initform)))
    (let ((object (make-soundness-write-narrow :checked 1)))
      (assert (eql (funcall write object 17) 17))
      (list (lambda ()
              (and (handler-case (progn (funcall write object 23) nil)
                     (type-error (condition) (eq properties (type-error-datum condition))))
                   (handler-case (progn (make-soundness-write-narrow :checked 42) nil)
                     (type-error (condition) (eq properties (type-error-datum condition))))))
            (lambda ()
              (unwind-protect
                   (and (eql (soundness-write-narrow-checked object) 17)
                        (eql (funcall write object 19) 19)
                        (eql (soundness-write-narrow-checked object) 19)
                        (eql (soundness-write-narrow-checked (make-soundness-write-narrow :checked 37)) 37))
                (setf (car cell) old)))))))

(let ((object (make-soundness-write-child)) (calls 0))
  ;; Finalizing the child during a parent write rebuilds its effective slots.
  (let ((*structure-write-hook*
          (lambda ()
            (assert (= (incf calls) 1))
            (miricl-mop:finalize-inheritance (class-of object)))))
    (setf (soundness-write-parent-checked object) 17))
  (assert (= calls 1))
  (assert (handler-case
              (progn (setf (soundness-write-parent-checked object) :invalid) nil)
            (type-error () t)))
  ;; The predicate replaces the declaration without changing the layout
  ;; or the old type cell. A parent writer must see the new first type.
  (let* ((slot (car (miricl-mop:class-slots (class-of object))))
         (raw (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%RAW-SLOTS")))
         (put (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%SET-RAW-SLOTS")))
         (old (funcall raw slot)) (fresh (copy-list old))
         (*structure-write-hook*
           (lambda () (incf calls) (funcall put slot fresh))))
    (setf (getf fresh :type) 'string)
    (assert (unwind-protect
                (handler-case
                    (progn (setf (soundness-write-parent-checked object) 18) nil)
                  (type-error () (and (= calls 2) (eq fresh (funcall raw slot)))))
              (funcall put slot old))))
  (assert (eql (soundness-write-child-checked object) 17)))

;; When DEFSTRUCT provides a writer function, APPLY supplies both arguments
;; before the child's type predicate can change the source list.
(when (fboundp '(setf soundness-write-parent-checked))
  (let* ((object (make-soundness-write-child))
         (other (make-soundness-write-child))
         (args (list 42 object))
         (writer (fdefinition '(setf soundness-write-parent-checked)))
         (call (miricl-compiler:compile-native
                 '(lambda (fn args) (multiple-value-list (apply fn args))))))
    (let ((*structure-write-hook* (lambda () (setf (car args) 7 (cadr args) other))))
      (assert (equal (funcall call writer args) '(42))))
    (assert (eq (cadr args) other))
    (assert (eql (soundness-write-child-checked object) 42))
    (assert (zerop (soundness-write-child-checked other)))))

;; These positional constructors are installed before the compiler is ready.
;; Call them from native code with omitted slots and no arguments.
(let ((check (miricl-compiler:compile-native
               '(lambda (thread socket)
                  (let ((item (funcall thread nil "Worker"))
                        (first (funcall socket))
                        (second (funcall socket)))
                    (and (equal "Worker" (miricl-threads:thread-name item))
                         (miricl-net::socket-p first) (miricl-net::socket-p second)
                         (not (eq first second))))))))
  (assert (funcall check #'miricl-threads::%new-thread #'miricl-net::%socket)))

(let ((calls 0))
  (defstruct (soundness-boa-finalization (:constructor soundness-refinalizing-boa (value)))
    (value 0 :type integer)
    (serial (progn
              (miricl-mop:finalize-inheritance (find-class 'soundness-boa-finalization))
              (incf calls))))
  (let ((constructor (symbol-function 'soundness-refinalizing-boa)))
    (dolist (n '(1 2))
      (let ((item (funcall constructor (- n))))
        (assert (eql (soundness-boa-finalization-value item) (- n)))
        (assert (eql (soundness-boa-finalization-serial item) n))))))

;; Retained initfunctions run in parameter order before remaining slots,
;; including after serialization. Explicit NIL suppresses the inherited thunk.
(let ((n 0))
  (defstruct (soundness-optional-boa
               (:constructor soundness-optional (&optional b (a) (c nil) d)))
    (serial (incf n)) (a (incf n)) (b (values (incf n) :extra)) (c (error "suppressed")) d)
  (defun check-soundness-optional-boa ()
    (setq n 0)
    (let ((ctor (symbol-function 'soundness-optional)))
      (flet ((check (args expected)
               (let* ((results (multiple-value-list (apply ctor args))) (item (car results)))
                 (assert (null (cdr results)))
                 (assert (equal (list (soundness-optional-boa-serial item)
                                      (soundness-optional-boa-a item)
                                      (soundness-optional-boa-b item)
                                      (soundness-optional-boa-c item)
                                      (soundness-optional-boa-d item)) expected)))))
        (assert (handler-case (progn (funcall ctor 1 2 3 4 5) nil) (program-error () t)))
        (check nil '(3 2 1 nil nil))
        (check '(nil) '(5 4 nil nil nil))
        (check '(1 2) '(6 2 1 nil nil))
        (check '(1 2 3 4) '(7 2 1 3 4))
        t))))
(assert (check-soundness-optional-boa))

;; An omitted optional argument can invalidate the class plist even when
;; every slot still corresponds to the parameter in the same position.
(defvar *soundness-boa-init-hook* nil)
(defstruct (soundness-boa-reentry (:constructor make-soundness-boa-reentry (a &optional b))
                                  (:constructor make-soundness-key-reentry))
  (a 0 :type (satisfies soundness-slot-integer-p))
  (b (progn (when *soundness-boa-init-hook* (funcall *soundness-boa-init-hook*)) 42)))

;; Change the declaration in place during initialization, before
;; exposing any raw property list. The same constructor must recover.
(let* ((get (symbol-function (miricl-compiler::compiler-primitive 10 1 "%GET")))
       (put (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%PUT")))
       (ctor (symbol-function 'make-soundness-key-reentry))
       (slots (funcall get (find-class 'soundness-boa-reentry) :slots))
       (slot (find 'b slots :key (lambda (item) (funcall get item :name))))
       (old (funcall get slot :type))
       (calls 0))
  (assert (eql (soundness-boa-reentry-b (funcall ctor :a 1)) 42))
  (unwind-protect
       (let ((*soundness-boa-init-hook*
               (lambda () (incf calls) (funcall put slot :type 'string))))
         (assert (handler-case (progn (funcall ctor :a 1) nil)
                   (type-error (c) (eql (type-error-datum c) 42))))
         (assert (and (= calls 1) (eq (funcall get slot :type) 'string))))
    (funcall put slot :type old))
  (assert (eql (soundness-boa-reentry-b (funcall ctor :a 1)) 42)))

(let ((ctor (symbol-function 'make-soundness-boa-reentry)) (calls 0))
  (assert (eql (soundness-boa-reentry-b (funcall ctor 1)) 42))
  (let* ((raw (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%RAW-SLOTS")))
         (properties (funcall raw (find-class 'soundness-boa-reentry)))
         (tail (last properties))
         (*soundness-boa-init-hook* (lambda () (incf calls) (setf (cdr tail) :bad))))
    (assert (unwind-protect
                (handler-case (progn (funcall ctor 1) nil)
                  (type-error (condition) (eq properties (type-error-datum condition))))
              (setf (cdr tail) nil))))
  (assert (= calls 1))
  (assert (eql (soundness-boa-reentry-b (funcall ctor 1)) 42)))

;; A's predicate runs after APPLY has supplied B. Changing the caller's
;; argument list must preserve the identity of B's original value.
(let* ((value (list :original))
       (args (list :a 1 :b value))
       (*structure-write-hook* (lambda () (setf (cadddr args) :changed)))
       (item (apply (symbol-function 'make-soundness-key-reentry) args)))
  (assert (eq (cadddr args) :changed))
  (assert (eq (soundness-boa-reentry-b item) value)))

;; B's plist can be replaced by A's type predicate or B's own initializer.
;; A match before a malformed suffix must still validate the whole new root.
(let* ((get (symbol-function (miricl-compiler::compiler-primitive 10 1 "%GET")))
       (raw (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%RAW-SLOTS")))
       (put (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%SET-RAW-SLOTS")))
       (class (find-class 'soundness-boa-reentry))
       (slots (funcall get class :slots))
       (slot (find 'b slots :key (lambda (item) (funcall get item :name))))
       (properties (funcall raw slot))
       (broken (copy-list properties)))
  ;; Check every borrowed spine before looking for a key absent from a cycle.
  (let ((ctor (symbol-function 'make-soundness-key-reentry))
        (cycle (list :unknown t)))
    (setf (cddr cycle) cycle)
    (flet ((reject (owner key)
             (let ((saved (funcall raw owner)))
               (assert (unwind-protect
                           (progn
                             (funcall put owner (if key (list* key cycle saved) cycle))
                             (handler-case (progn (funcall ctor :a 1) nil)
                               (type-error (condition) (eq cycle (type-error-datum condition)))))
                         (funcall put owner saved)))
               (assert (eql (soundness-boa-reentry-b (funcall ctor :a 1)) 42)))))
      (reject class nil)
      (reject class :struct-initargs)
      (reject slot :initargs)))
  (setf (cdr (last broken)) broken)
  (dolist (keyword-p '(nil t))
    (let ((ctor (symbol-function (if keyword-p 'make-soundness-key-reentry 'make-soundness-boa-reentry)))
          (calls 0))
      (flet ((construct () (if keyword-p (funcall ctor :a 1) (funcall ctor 1 42)))
             (replace-properties () (incf calls) (funcall put slot broken)))
        (assert (eql (soundness-boa-reentry-b (construct)) 42))
        (assert (unwind-protect
                    (let ((*structure-write-hook* (unless keyword-p #'replace-properties))
                          (*soundness-boa-init-hook* (when keyword-p #'replace-properties)))
                      (handler-case (progn (construct) nil)
                        (type-error (condition) (eq broken (type-error-datum condition)))))
                  (funcall put slot properties)))
        (assert (= calls 1))
        (assert (eql (soundness-boa-reentry-b (construct)) 42))))))

(defstruct (soundness-sparse (:constructor soundness-sparse (&aux x y))
                             (:constructor soundness-full))
  x y)

(let* ((a (soundness-sparse)) (b (soundness-sparse))
       (payload (list "Abc")) (control (soundness-full :x (list "abc") :y nil)))
  (setf (soundness-sparse-x a) payload
        (soundness-sparse-y a) nil
        (slot-value b 'y) nil
        (slot-value b 'x) (list "abc"))
  (assert (equalp a b))
  (assert (equalp a control))
  (let ((copy (copy-structure a)))
    (assert (equalp copy control))
    (assert (eq (soundness-sparse-x copy) payload))
    (setf (soundness-sparse-y copy) 1)
    (assert (null (soundness-sparse-y a)))
    (assert (not (equalp copy a))))
  (setf (soundness-sparse-x b) (list "xyz"))
  (assert (not (equalp a b))))

(let ((call (miricl-compiler:compile-native
              '(lambda (reader object) (funcall reader object))))
      (captured #'soundness-sparse-x)
      (object (soundness-full :x nil :y 42)))
  (unwind-protect
       (progn
         (setf (symbol-function 'soundness-selected-reader) captured)
         (assert (equal (multiple-value-list (funcall call captured object)) '(nil)))
         (assert (handler-case
                     (progn (funcall call captured (make-soundness-write nil)) nil)
                   (type-error () t)))
         (assert (handler-case (progn (funcall call captured (soundness-sparse)) nil)
                   (unbound-slot () t)))
         (setf (symbol-function 'soundness-selected-reader) #'soundness-sparse-y)
         (assert (eql (funcall call (symbol-function 'soundness-selected-reader) object) 42))
         (assert (null (funcall call captured object))))
    (fmakunbound 'soundness-selected-reader)))

;; The image boundary can supply a private GC array inside a Lisp list.
;; Install each malformed descriptor list only for the comparison under test.
(defun soundness-check-structure-slots (foreign-slots)
  (let* ((class (find-class 'soundness-sparse))
         (get (symbol-function (miricl-compiler::compiler-primitive 10 1 "%GET")))
         (put (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%PUT")))
         (slots (funcall get class :slots))
         (cycle (list (car slots)))
         (left (soundness-full :x "a" :y 42))
         (right (soundness-full :x "A" :y 42)))
    ;; An early :NAME match must not hide a private array in a later value.
    ;; Repair the same descriptor and retry the accessor installation.
    (let ((allocate (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%ALLOCATE")))
          (maker (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%STRUCTURE-FUNCTION"))))
      ;; Capture an in-range hint for the wrong slot. A compiled call
      ;; must still read X by name after the original layout is restored.
      (let* ((x (find 'x slots :key (lambda (slot) (funcall get slot :name))))
             (y (find 'y slots :key (lambda (slot) (funcall get slot :name))))
             (old (funcall get x :location))
             (wrong (funcall get y :location))
             (call (miricl-compiler:compile-native '(lambda (reader object) (funcall reader object)))))
        (assert (/= old wrong))
        (let ((reader (unwind-protect
                          (progn (funcall put x :location wrong)
                                 (assert (eql wrong (funcall get x :location)))
                                 (funcall maker (lambda (item) (soundness-sparse-x item)) class x 0))
                        (funcall put x :location old))))
          (assert (equal (funcall call reader left) "a"))))
      (dolist (padding '(0 64))
        (let* ((properties (list* :name 'x :location 0 (make-list padding)))
               (end (last properties))
               (slot (funcall allocate (class-of (car slots)) properties))
               (owner (funcall allocate (class-of class) (list :slots (list slot)))))
          (flet ((install () (funcall maker (lambda (x) x) owner slot 0)))
            (setf (cdr end) (cons :extra foreign-slots))
            (assert (handler-case (progn (install) nil)
                      (type-error (condition) (eq properties (type-error-datum condition)))))
            (setf (cdr end) nil)
            (assert (functionp (install)))))))
    (setf (cdr cycle) cycle)
    (dolist (invalid (list foreign-slots cycle) t)
      (assert (unwind-protect
                  (progn (funcall put class :slots invalid)
                         (handler-case (progn (equalp left right) nil)
                           (error () t)))
                (funcall put class :slots slots)))
      (assert (equalp left right)))))

(defun soundness-check-structure-copy (foreign-tail foreign-element)
  (let* ((class (find-class 'soundness-sparse))
         (allocate (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%ALLOCATE")))
         (storage (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%RAW-SLOTS")))
         (valid (soundness-full :x 42))
         (cycle (list 'x 42)))
    (setf (cddr cycle) cycle)
    ;; Borrowed property lists can contain private values or have a
    ;; malformed suffix even when the requested slot comes first.
    (dolist (broken (list (cons 'x (cdr foreign-element))
                          (list* 'x 7 foreign-tail)
                          cycle))
      (let ((object (funcall allocate class broken)))
        (assert (handler-case (progn (soundness-sparse-x object) nil) (error () t)))
        (assert (handler-case (progn (setf (soundness-sparse-x object) 11) nil) (error () t)))
        (assert (eql (soundness-sparse-x valid) 42))))
    (dolist (invalid (list cycle (list 'x) foreign-tail foreign-element) t)
      (let ((object (funcall allocate class invalid)))
        (assert (eq (class-of object) class))
        (assert (eq (funcall storage object) invalid))
        (dolist (copy (list #'copy-structure #'copy-soundness-sparse))
          (assert (handler-case (progn (funcall copy object) nil) (error () t)))
          (assert (eql (soundness-sparse-x (funcall copy valid)) 42)))))))

(defstruct (soundness-marker (:type list) :named) item)

;; An installed writer must reject a cyclic declaration even if :TYPE
;; occurs before the cycle, and terminate if that indicator disappears.
(let ((get (symbol-function (miricl-compiler::compiler-primitive 10 1 "%GET")))
      (raw (symbol-function (miricl-compiler::compiler-primitive 10 1 "%%RAW-SLOTS"))))
  (flet ((check (class object reader writer)
           (let* ((properties (funcall raw (car (funcall get class :slots))))
                  (key (member :type properties)) (tail (last properties)))
             (assert key)
             (dolist (indicator '(:type :missing))
               (assert (eql (funcall writer object 17) 17))
               (assert (unwind-protect
                           (progn (setf (car key) indicator (cdr tail) properties)
                                  (handler-case (progn (funcall writer object 23) nil)
                                    (type-error (condition) (eq properties (type-error-datum condition)))))
                         (setf (cdr tail) nil (car key) :type)))
               (assert (eql (funcall reader object) 17))
               (assert (eql (funcall writer object 19) 19))
               (assert (eql (funcall reader object) 19))))))
    (check (find-class 'soundness-write-narrow) (make-soundness-write-narrow)
           #'soundness-write-narrow-checked
           (miricl-compiler:compile-native '(lambda (x v) (setf (soundness-write-narrow-checked x) v))))
    (check (get 'soundness-marker (miricl-compiler::compiler-primitive 10 1 "%TYPED-STRUCTURE"))
           (make-soundness-marker) #'soundness-marker-item
           (miricl-compiler:compile-native '(lambda (x v) (setf (soundness-marker-item x) v))))))

(defun soundness-check-structure-marker (foreign-marker-list)
  (and (handler-case (progn (soundness-marker-p foreign-marker-list) nil)
         (error () t))
       (not (soundness-marker-p '(:different)))
       (soundness-marker-p (make-soundness-marker))
       (handler-case (progn (soundness-marker-item (cons 'soundness-marker foreign-marker-list)) nil)
         (error () t))
       (eql (soundness-marker-item (make-soundness-marker :item 42)) 42)))
