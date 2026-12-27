(defpackage #:soundness-constructor-callback (:use #:cl))
(in-package #:soundness-constructor-callback)

(defclass record () ((payload :initarg :payload :accessor record-payload) (written-slot)))
(defvar *compute* nil)
(defclass computed-record (record) ((computed :type integer :initform (funcall *compute*))))

(defun install-writer ()
  (eval '(defmethod (setf miricl-mop:slot-value-using-class) :after
           ((value (eql 99)) class (object record) slot)
           (declare (ignore value class))
           (setf (slot-value object 'written-slot) (miricl-mop:slot-definition-name slot)))))

(defun check-writer ()
  (let* ((class (find-class 'record)) (method nil)
         (held #'(setf record-payload)) (existing (make-instance class :payload nil))
         (direct (make-instance class :payload nil)))
    (dotimes (i 12) (make-instance class :payload i) (funcall held i existing))
    (setf (slot-value direct 'payload) 1)
    (assert (= (slot-value direct 'payload) 1))
    (unwind-protect
         (progn
           (setf method (install-writer))
           ;; A warmed location must respect a new value-specific writer,
           ;; even after a read and a write for which it does not apply.
           (assert (= (slot-value direct 'payload) 1))
           (setf (slot-value direct 'payload) nil)
           (assert (not (slot-boundp direct 'written-slot)))
           (assert (equal (multiple-value-list (setf (slot-value direct 'payload) 99)) '(99)))
           (assert (and (= (record-payload direct) 99)
                        (eq (slot-value direct 'written-slot) 'payload)))
           ;; The writer must also apply when none of the intervening
           ;; constructions used its EQL-specialized value.
           (dotimes (i 12) (make-instance class :payload i) (funcall held i existing))
           (assert (not (slot-boundp existing 'written-slot)))
           (assert (equal (multiple-value-list (funcall held 99 existing)) '(99)))
           (assert (and (= (record-payload existing) 99)
                        (eq (slot-value existing 'written-slot) 'payload)))
           (let ((object (make-instance class :payload 99)))
             (and (= (slot-value object 'payload) 99)
                  (eq (slot-value object 'written-slot) 'payload))))
      (when method (remove-method #'(setf miricl-mop:slot-value-using-class) method)))))

(defun check-initfunction ()
  (let ((class (find-class 'computed-record)) (method nil) (calls 0))
    (let ((*compute* (lambda () 1)))
      (dotimes (i 12) (make-instance class :payload i)))
    (unwind-protect
         (let ((*compute* (lambda () (incf calls) (setf method (install-writer)) 99)))
           (let ((object (make-instance class :payload 7)))
             (and (= calls 1) (= (slot-value object 'payload) 7)
                  (= (slot-value object 'computed) 99)
                  (eq (slot-value object 'written-slot) 'computed))))
      (when method (remove-method #'(setf miricl-mop:slot-value-using-class) method)))))

;; Both the warmup values and NIL satisfy the slot type. A new writer
;; installed by an initform must still see that initform's result.
(defclass paired-record ()
  ((left :type symbol :initform (funcall *compute*))
   (right :type symbol :initform (funcall *compute*))))

(defun check-compiled-initfunction-writer (compiler)
  (let ((worker (funcall compiler
                 '(lambda () (values (make-instance 'paired-record))))))
    (let ((*compute* (lambda () :warm)))
      (dotimes (i 12) (funcall worker)))
    (let ((calls 0) (method nil))
      (unwind-protect
           (let* ((*compute*
                    (lambda ()
                      (incf calls)
                      (setf method
                            (eval '(defmethod (setf miricl-mop:slot-value-using-class) :after
                                     ((value (eql nil)) class (object paired-record) slot)
                                     (declare (ignore value class))
                                     (let ((other (ecase (miricl-mop:slot-definition-name slot)
                                                    (left 'right) (right 'left))))
                                       (setf (slot-value object other)
                                             (if (slot-boundp object other) :replayed :written))))))
                      (values nil :secondary)))
                  (object (funcall worker))
                  (left (slot-value object 'left))
                  (right (slot-value object 'right)))
             ;; Whichever initform ran first, its writer bound the other slot.
             (and (= calls 1) (or (and (null left) (eq right :written))
                                  (and (null right) (eq left :written)))))
        (when method (remove-method #'(setf miricl-mop:slot-value-using-class) method))))))

;; A direct SHARED-INITIALIZE can encounter a new writer after an earlier
;; store. Unbind any completed slot so a replay would run its initform again.
(defun check-shared-resume ()
  (let ((object (allocate-instance (find-class 'paired-record)))
        (calls 0) (method nil) (writes nil) (removed nil))
    (unwind-protect
         (let ((*compute*
                 (lambda ()
                   (ecase (incf calls)
                     (1 :first)
                     (2
                      (setq removed (find-if (lambda (name) (slot-boundp object name))
                                             '(left right)))
                      (when removed (slot-makunbound object removed))
                      (setq method
                            (defmethod (setf miricl-mop:slot-value-using-class) :after
                                ((value (eql nil)) class (x paired-record) slot)
                              (declare (ignore value class))
                              (assert (eq x object))
                              (push (miricl-mop:slot-definition-name slot) writes)))
                      (values nil :discarded))))))
           (and (eq object (shared-initialize object '(left right)))
                (= calls 2) (= (length writes) 1)
                (null (slot-value object (first writes)))
                ;; Either slot may run first. Its value must survive unless
                ;; the second initform observed and removed it.
                (let ((other (ecase (first writes) (left 'right) (right 'left))))
                  (if removed
                      (and (eq removed other) (not (slot-boundp object other)))
                      (eq (slot-value object other) :first)))))
      (when method (remove-method #'(setf miricl-mop:slot-value-using-class) method)))))

(defclass changing-record (computed-record) ())

(defun check-compiled-initfunction-redefinition (compiler)
  (let ((worker (funcall compiler
                 '(lambda (p) (values (make-instance 'changing-record :payload p))))))
    (let ((*compute* (lambda () 1)))
      (dotimes (i 12) (funcall worker i)))
    (unwind-protect
         (let* ((calls 0)
                (*compute* (lambda ()
                             (when (= (incf calls) 1)
                               (eval '(defclass changing-record (computed-record)
                                        ((added :initform :new)))))
                             42))
                (object (funcall worker :supplied)))
           (and (= calls 1) (= (slot-value object 'computed) 42)
                (eq (slot-value object 'payload) :supplied)
                (eq (slot-value object 'added) :new)))
      (eval '(defclass changing-record (computed-record) ())))))

(defclass default-parent ()
  ((payload :initarg :payload) (serial :initarg :serial))
  (:default-initargs :serial (funcall *compute*)))
(defclass default-child (default-parent) ())

(defun check-default-redefinition ()
  (let ((calls 0) (class (find-class 'default-child)))
    (let ((*compute* (lambda () :warm)))
      (dotimes (i 3) (make-instance class :payload i))
      ;; While defaulting the outer call, install a hook and immediately
      ;; reuse the same effective keys. Both calls must see the hook once.
      (let ((method nil) (defaults 0))
        (unwind-protect
             (let* ((*compute*
                      (lambda ()
                        (incf defaults)
                        (assert (= defaults 1))
                        (setq method
                              (eval '(defmethod shared-initialize :after
                                         ((object default-child) (slots (eql t)) &key)
                                       (incf (slot-value object 'serial)))))
                        (let ((inner (make-instance class :payload :inner :serial 40)))
                          (assert (= (slot-value inner 'serial) 41))
                          (slot-value inner 'serial))))
                    (outer (make-instance class :payload :outer)))
               (assert (and (= defaults 1) (= (slot-value outer 'serial) 42)
                            (eq (slot-value outer 'payload) :outer))))
          (when method (remove-method #'shared-initialize method))))
      (dotimes (i 3)
        (assert (eq (slot-value (make-instance class :payload i) 'serial) :warm))))
    (let* ((*compute*
             (lambda ()
               (incf calls)
               (eval '(defclass default-parent ()
                        ((added :initform 81) (serial :initarg :serial) (payload :initarg :payload))
                        (:default-initargs :serial :next)))
               :current))
           (current (make-instance class :payload 17))
           (next (make-instance class :payload 19)))
      (and (= calls 1)
           (= (slot-value current 'added) 81) (= (slot-value current 'payload) 17)
           (eq (slot-value current 'serial) :current)
           (= (slot-value next 'payload) 19) (eq (slot-value next 'serial) :next)))))

(defclass shared-arguments () ((payload :initarg :original :initarg :alias)))
(defvar *replace-arguments* nil)
(defmethod shared-initialize :around ((object shared-arguments) slots &rest args)
  (declare (ignore args))
  (if *replace-arguments*
      (call-next-method object slots :alias :changed :original :ignored)
      (call-next-method)))

(defun check-shared-arguments ()
  (let ((class (find-class 'shared-arguments)))
    (dotimes (i 3)
      (make-instance class :alias i :original nil)
      (make-instance class :original i))
    (let ((*replace-arguments* t))
      (eq (slot-value (make-instance class :original :caller) 'payload) :changed))))

(defclass constant-slot () ((payload :initform 37)))

(defun constant-slot-function ()
  (miricl-mop:slot-definition-initfunction
   (find 'payload (miricl-mop:class-slots (find-class 'constant-slot))
         :key #'miricl-mop:slot-definition-name)))

(defun warm-constant-slot ()
  (dotimes (i 3) (make-instance 'constant-slot))
  (= (slot-value (make-instance 'constant-slot) 'payload) 37))

(defun rejects-private-constant (shared)
  (let ((object (when shared (allocate-instance (find-class 'constant-slot)))))
    (handler-case
        (progn (if shared (shared-initialize object t) (make-instance 'constant-slot)) nil)
      (error () (or (null object) (not (slot-boundp object 'payload)))))))

(defclass site-record ()
  ((payload :initarg :p :type integer)
   (mirror :initarg :p :type number)
   (q :initarg :q :initform (list 1))))
(defclass site-child (site-record) ((serial :initarg :serial))
  (:default-initargs :serial 4))
(defvar *site-calls* 0)

(defun check-nested-shared-initialize (compiler)
  ;; A warmed constructor must observe a new SHARED-INITIALIZE method
  ;; installed by INITIALIZE-INSTANCE on the very same call.
  (let* ((worker (funcall compiler
                  '(lambda (x) (values (make-instance 'site-child :p x :p 9)))))
         (hook nil)
         (before
           (defmethod initialize-instance :before ((object site-child) &rest args &key p)
             (setf (slot-value object 'q) nil)
             (when (eql p 7)
               (assert (equal args '(:p 7 :p 9 :serial 4)))
               (setq hook
                     (eval '(defmethod shared-initialize :after
                                ((object site-child) (slots (eql t)) &key)
                              (incf (slot-value object 'serial)))))))))
    (unwind-protect
         (progn
           (dotimes (i 3) (assert (null (slot-value (funcall worker i) 'q))))
           (let ((object (funcall worker 7)))
             (assert (and hook (= (slot-value object 'serial) 5)
                          (= (slot-value object 'payload) 7)
                          (null (slot-value object 'q))))))
      (when hook (remove-method #'shared-initialize hook))
      (remove-method #'initialize-instance before))
    (= (slot-value (funcall worker 8) 'serial) 4)))

(defclass wide-record (site-child)
  ((a :initarg :a) (b :initarg :b) (c :initarg :c) (d :initarg :d) (e :initarg :e)))

(defun check-compiled-site-arities (compiler)
  (let ((keys '(:p :p :q :a :b :c :d :e))
        (slots '(payload payload q a b c d e)))
    (dolist (pairs '(0 1 2 3 7 8) t)
      (let ((worker (funcall compiler
                     `(lambda (probe)
                        (values (make-instance (funcall probe 0)
                                  ,@(loop for key in keys for i from 1 to pairs
                                          append (list key `(funcall probe ,i))))))))
            (previous nil))
        (dotimes (trial 3)
          (let* ((order nil)
                 (object (funcall worker
                                  (lambda (i)
                                    (push i order)
                                    (if (zerop i) 'wide-record (+ (* trial 10) i))))))
            (assert (and (equal order (loop for i from pairs downto 0 collect i))
                         (= (slot-value object 'serial) 4)))
            (if (zerop pairs)
                (let ((q (slot-value object 'q)))
                  (assert (and (equal q '(1)) (not (eq q previous))
                               (not (slot-boundp object 'payload))))
                  (setf previous q))
                (loop for slot in slots for i from 1 to pairs
                      do (assert (= (slot-value object slot)
                                    (+ (* trial 10) (if (= i 2) 1 i))))))))))))

(defun check-compiled-sites (compiler)
  (let* ((class (find-class 'site-record))
         (child (find-class 'site-child))
         (literal (funcall compiler
                    '(lambda (p) (values (make-instance 'site-record :q :fixed :p p)))))
         (keyed (funcall compiler
                  '(lambda (key x)
                     (values (make-instance 'site-record (funcall key) x :q :fixed :p 17)))))
         (dynamic (funcall compiler
                    '(lambda (probe)
                       (values (make-instance (funcall probe 0)
                                              :p (funcall probe 1) :p (funcall probe 2))))))
         (with-unknown (funcall compiler
                         '(lambda (class allow)
                            (values (make-instance class :unknown 1 :allow-other-keys allow)))))
         (seen nil) (*site-calls* 0))
    (dotimes (i 6)
      (let* ((events nil)
             (results (multiple-value-list
                       (funcall dynamic
                                (lambda (step)
                                  (push step events)
                                  (values (case step (0 (if (evenp i) 'site-record child))
                                                     (1 i) (2 :ignored))
                                          :secondary)))))
             (object (first results))
             (q (slot-value object 'q)))
        (assert (and (equal events '(2 1 0)) (= (length results) 1)
                     (eq (class-of object) (if (evenp i) class child))
                     (= (slot-value object 'payload) i)
                     (equal q '(1)) (not (member q seen))))
        (push q seen))
      ;; Reuse the same literal keys with different integer representations.
      ;; Both typed slots must receive the current call's value.
      (let* ((value (if (oddp i) i (ash 1 (+ 70 i))))
             (object (funcall literal value)))
        (assert (and (eq (class-of object) class)
                     (= (slot-value object 'payload) (slot-value object 'mirror) value)
                     (eq (slot-value object 'q) :fixed))))
      (assert (eq (class-of (funcall with-unknown class t)) class)))
    (assert (handler-case (progn (funcall with-unknown class nil) nil) (error () t)))
    (assert (eq (class-of (funcall with-unknown class t)) class))
    ;; Reuse one site with a different leftmost key and a different method
    ;; set. Evaluate the key exactly once, before selecting the constructor.
    (let ((key (lambda () :p)) (calls 0) (method nil))
      (flet ((construct (x)
               (funcall keyed (lambda () (incf calls) (funcall key)) x)))
        (unwind-protect
             (progn
               (dotimes (i 3) (assert (= i (slot-value (construct i) 'payload))))
               (setq key (lambda () :q))
               (let ((object (construct :new)))
                 (assert (and (eq :new (slot-value object 'q))
                              (= 17 (slot-value object 'payload)))))
               (setq key (lambda ()
                           (setq method (eval '(defmethod initialize-instance :after
                                                  ((object site-record) &key)
                                                (setf (slot-value object 'q) :changed))))
                           :q))
               (assert (eq :changed (slot-value (construct :last) 'q)))
               (assert (= calls 5)))
          (when method (remove-method #'initialize-instance method)))))
    (unwind-protect
         (flet ((probe (step) (if (zerop step) 'site-alias 17)))
           (setf (find-class 'site-alias) class)
           (dotimes (i 3) (assert (eq (class-of (funcall dynamic #'probe)) class)))
           (setf (find-class 'site-alias) child)
           (let ((object (funcall dynamic #'probe)))
             (assert (and (eq (class-of object) child) (= (slot-value object 'serial) 4)))))
      (setf (find-class 'site-alias) nil))
    (dotimes (i 3) (funcall literal i))
    (let ((method (eval '(defmethod shared-initialize :after
                             ((object site-record) (slots (eql t)) &key p)
                           (incf *site-calls*)
                           (setf (slot-value object 'q) p)))))
      (unwind-protect
           (assert (and (= (slot-value (funcall literal 19) 'q) 19)
                        (= *site-calls* 1)))
        (remove-method #'shared-initialize method)))
    (assert (and (eq (slot-value (funcall literal 20) 'q) :fixed) (= *site-calls* 1)))
    (let ((designator (funcall literal 21))
          (full (funcall compiler
                 '(lambda (object) (make-instance object :p 23))))
          (method (eval '(defmethod make-instance ((object site-record) &key p)
                           (incf *site-calls*)
                           (values p (slot-value object 'payload))))))
      (unwind-protect
           (and (equal (multiple-value-list
                        (funcall dynamic (lambda (step) (if (zerop step) designator step))))
                       '(1))
                (equal (multiple-value-list (funcall full designator)) '(23 21))
                (= *site-calls* 3))
        (remove-method #'make-instance method)))))

;; The same indirect call can alternate between MAKE-INSTANCE and an
;; unrelated function. Check rejection and recovery on the warmed site.
(defun check-indirect-constructor (compiler)
  (let ((construct (funcall compiler
                     '(lambda (fn class key value)
                        (values (funcall fn class key value)))))
        (mispaired (funcall compiler
                     '(lambda (fn class) (values (funcall fn class :q)))))
        (class (find-class 'site-record)))
    (dotimes (i 17)
      (let ((object (funcall construct #'make-instance class :p i)))
        (assert (= i (slot-value object 'payload) (slot-value object 'mirror)))))
    (assert (handler-case (progn (funcall mispaired #'make-instance class) nil)
              (error () t)))
    (assert (handler-case (progn (funcall construct #'make-instance class :unknown 2) nil)
              (error () t)))
    (assert (equal (multiple-value-list
                     (funcall construct
                              (lambda (x key v) (values (list x key v) :more))
                              3 :k 5))
                   '((3 :k 5))))
    (let ((object (funcall construct #'make-instance class :q nil)))
      (and (null (slot-value object 'q)) (not (slot-boundp object 'payload))))))
