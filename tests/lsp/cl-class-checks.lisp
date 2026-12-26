;;;; Slot and class option ranges.
(defclass incomplete ()) ;; invalid-class defclass
(defstruct) ;; invalid-class defstruct
(define-condition) ;; invalid-class define-condition
(defclass cl:nil () ()) ;; invalid-class cl:nil
(defclass wrong-parent parent ()) ;; invalid-superclass parent
(defclass self (SELF) ()) ;; invalid-superclass SELF
(defclass duplicate (base extra |BASE|) ()) ;; invalid-superclass |BASE|
(defclass invalid () ((:count :initform 0))) ;; invalid-slot :count
(defclass broken () ((:invalid :type))) ;; invalid-slot :invalid
(defclass repeated () (name (NAME :reader lookup))) ;; duplicate-slot NAME
(define-condition problem () ((detail :initarg :detail) |DETAIL|)) ;; duplicate-slot |DETAIL|
(defclass defaults () ((x 0))) ;; invalid-slot-option 0
(defclass doc () ((x :documentation 3))) ;; invalid-slot-option 3
(defclass allocation () ((x :allocation :shared))) ;; invalid-slot-option :shared
(defclass getter () ((x :reader nil))) ;; invalid-slot-option nil
(defclass setter () ((x :writer (write x)))) ;; invalid-slot-option (write x)
(defclass key () ((x :initarg "name"))) ;; invalid-slot-option "name"
(defclass repeated-option () ((x :type t :type fixnum))) ;; duplicate-slot-option :type
(define-condition repeated-default () ((v :initform 1 :INITFORM 2))) ;; duplicate-slot-option :INITFORM
(defclass conflicting () () (:metaclass one) (:METACLASS two)) ;; duplicate-class-option :METACLASS
(defclass no-value () () (:documentation)) ;; invalid-class-option :documentation
(defclass missing-default () () (:default-initargs :a 1 :b)) ;; invalid-class-option :b
(defclass twice () () (:default-initargs :name "🎵" :NAME "two")) ;; duplicate-default-initarg :NAME
(define-condition wrong-option () () (:report "first") (:REPORT "second")) ;; duplicate-class-option :REPORT
(define-condition bad-report () () (:report 123)) ;; invalid-class-option 123
(define-condition bad-meta () () (:documentation :about)) ;; invalid-class-option :about

;;;; Structure slots are compared by the case-sensitive symbol name.
(defstruct overlap field :FIELD) ;; duplicate-slot :FIELD
(defstruct (child (:include parent (size 4))) SIZE) ;; duplicate-slot SIZE
(defstruct counter (n 0 :read-only)) ;; invalid-slot-option :read-only
(defstruct item (status :type :type symbol :TYPE t)) ;; duplicate-slot-option :TYPE
(defstruct (m (:include a) (:include b)) x) ;; duplicate-class-option :include
(defstruct (off (:initial-offset 3)) x) ;; invalid-class-option :initial-offset
(defstruct (negative (:type list) (:initial-offset -2)) x) ;; invalid-class-option -2
(defstruct (unnamed (:type vector) (:predicate ok-p)) x) ;; invalid-class-option :predicate
(defstruct (typed (:print-object show) (:type list)) x) ;; invalid-class-option :print-object
(defstruct (twice-printed (:print-object show) (:print-function print-it))) ;; invalid-class-option :print-function
(defstruct (conflict (:constructor nil) (:constructor make-it))) ;; invalid-class-option :constructor
(defstruct (malformed (:constructor new-it args)) x y) ;; invalid-class-option args
(defstruct (too-many (:copier copy another)) x) ;; invalid-class-option :copier

;;;; Method specializers and generic function lambda lists.
(defgeneric calculate (x &optional (y 1))) ;; invalid-generic (y 1)
(defgeneric (setf) (x)) ;; invalid-generic (setf)
(defgeneric) ;; invalid-generic defgeneric
(defgeneric update (x &key ((:data y) nil yp))) ;; invalid-generic ((:data y) nil yp)
(defgeneric operate ((a integer))) ;; invalid-generic (a integer)
(defgeneric log-call (a &aux temp)) ;; invalid-generic &aux
(defgeneric sort-them (a b) (:argument-precedence-order b B)) ;; invalid-generic B
(defgeneric render (a b) (:argument-precedence-order a)) ;; invalid-generic :argument-precedence-order
(defgeneric visit (x) (declare (inline visit))) ;; invalid-generic inline
(defgeneric measure (v) (:method ((v (eql))) v)) ;; invalid-specializer (eql)
(defmethod distance :around ((a (cl:eql 1 2))) a) ;; invalid-specializer (cl:eql 1 2)
(defmethod install ((value (or string symbol))) value) ;; invalid-specializer (or string symbol)
(defmethod malformed ((a string extra)) a) ;; invalid-method (a string extra)
(defmethod missing :before) ;; invalid-method defmethod
(defmethod (not-a-setter name) (x) x) ;; invalid-method (not-a-setter name)
(defmethod) ;; invalid-method defmethod

;;;; Repeated readers and initargs, renamed keys, extension points and data.
(defclass future (pending)
  ((x :initarg :x :initarg value :reader x1 :reader x2 :writer (cl:setf x2)
      :writer write-x :accessor first-x :accessor second-x :initform (error "deferred"))
   (|x| :type (satisfies custom-p) :allocation :class)
   (left::shared :initarg :left) (right::shared :initarg :right))
  (:default-initargs :x '(:x) value nil) (:documentation "Example"))
(defclass extended () ((a :allocation :custom :storage :heap)) (:metaclass my-class) (:mode :custom))
(defclass uncertain () ((x . (:type t)) (y :initform #.(error "never read this"))))
(defclass simple nil nil)
(define-condition notice (condition)
  ((message :reader message-text :initarg :message :initarg :alternative))
  (:report (lambda (c stream) (print (message-text c) stream))))
(define-condition ready () () (:report describe-readiness))
(defstruct (vector-item (:type vector) :named (:initial-offset 3) :predicate :copier)
  "An item." (data 42 :type string :read-only :yes) data-2)
(defstruct (position-record (:type list) (:predicate nil) (:constructor nil)) (value :type))
(defstruct (complex-record (:conc-name) (:constructor) (:constructor construct (a &optional b))
                           (:constructor build (temp &key ((:data a) temp) &aux (b a))))
  a b |b|)
(defstruct (derived (:include base (a 1 :type integer)) (:print-object (lambda (x s) (print x s)))) b)
(defstruct (plain (:type list) (:predicate nil)) t nil :name)
(defstruct (unseen . ((:type vector))) item)
(defgeneric combine (a b &optional (c) &key ((:public d)) &allow-other-keys)
  (declare (optimize (speed 3))) (declare (optimize (space 1)))
  (:argument-precedence-order b a)
  (:method ((x cons) y &optional (z 0 supplied) &key public &allow-other-keys)
    (list x y z supplied public)))
(defmethod (setf coord) :before (v (obj point)) (print (list v obj)))
(defmethod compute :around :custom ((x (eql (find-class 't))) y &optional (z y zp) &aux (x z))
  (list x zp))
(defmethod open-record ((object (custom-specializer argument))) object)
(defmethod empty-method nil (list 42))
(defmethod no-read ((x (eql #.(error "never read this")))) x)
(defmethod uncertain ((x . (integer))) x)
'(defclass quoted () (x x))
(macrolet ((hide (form) (list 'quote form))) (hide (defstruct item a a)))
