;;;; Live CALL-METHOD contexts and once-only qualifier effects across dispatch changes.
(defpackage #:soundness-effective-calls (:use #:cl))
(in-package #:soundness-effective-calls)

(defgeneric dispatch (object &key))
(defvar *events* nil)
(defvar *action* nil)
(defvar *effective* nil)
(defvar *base* nil)
(defvar *bad-next* nil)

(defmethod dispatch :before ((object integer) &key (aux nil supplied))
  (push (list :before aux supplied) *events*)
  (when (eq *action* :before-next) (call-next-method)))

(defmethod dispatch ((object integer) &rest arguments)
  (declare (ignore arguments))
  (push :integer *events*)
  (case *action*
    (:exit (throw 'leave :escaped))
    (otherwise (call-next-method))))

(defmethod dispatch ((object t) &rest arguments)
  (push :base *events*)
  (when (eq *action* :primary-next) (return-from dispatch (call-next-method)))
  (values object arguments nil 3 4 5 6 7 :last))

(defmethod no-next-method ((gf (eql #'dispatch)) method &rest args)
  (push :no-next *events*)
  (values method args))

(defmethod dispatch :after ((object integer) &rest arguments)
  (push :after *events*)
  (case *action*
    (:after-next (call-next-method))
    (:replace
     (miricl-mop:set-funcallable-instance-function
       #'dispatch (lambda (&rest args) (push :replacement *events*) (values :new args)))
     (assert (equal (multiple-value-list (funcall #'dispatch object :aux :nested))
                    (list :new (list object :aux :nested)))))))

(defun prepare ()
  ;; Retain the actual callable installed by generic dispatch. Its public
  ;; unary entry accepts a fresh proper argument list, including after restore.
  (let* ((generic #'dispatch) (args '(12 :aux nil :aux :later))
         (result (multiple-value-list (apply generic args)))
         (methods (compute-applicable-methods generic args))
         (get (miricl-compiler::compiler-primitive 10 1 "%GET"))
         (row (find methods (funcall get generic :cache) :key #'fifth :test #'equal)))
    (assert (equal result '(12 (:aux nil :aux :later) nil 3 4 5 6 7 :last)))
    (assert (equal (reverse *events*) '((:before nil t) :integer :base :after)))
    (assert row)
    (setq *effective* (third row)
          *base* (find-method generic nil (list (find-class t)))))
  t)

(defun check-held ()
  (let* ((*events* nil) (*action* :primary-next) (args (list 42 :aux nil))
         (result (multiple-value-list (funcall *effective* args))))
    (assert (eq *base* (find-method #'dispatch nil (list (find-class t)))))
    (assert (eq *base* (first result)))
    (assert (equal args (second result)))
    (assert (equal (reverse *events*) '((:before nil t) :integer :base :no-next :after))))
  t)

(defun check-invalid ()
  ;; Return the invalid input through the public MOP. Nest CALL-METHOD under
  ;; PROGN so the actual effective form takes the general expansion path.
  (let ((hook nil)
        (cycle (list *base*)))
    (rplacd cycle cycle)
    (unwind-protect
         (progn
           (setq hook
                 (eval '(defmethod miricl-mop:compute-effective-method :around
                            ((generic (eql #'dispatch)) combination methods)
                          (declare (ignore combination methods))
                          (if *bad-next*
                              (list 'progn (list 'call-method *base* *bad-next*))
                              (call-next-method)))))
           (dolist (bad (list (cons *base* 12) cycle (list :invalid)))
             (let ((*bad-next* bad) (*events* nil))
               (assert (handler-case (progn (dispatch 42) nil)
                         (type-error (condition)
                           (let ((*print-circle* t))
                             (plusp (length (princ-to-string condition)))))))
               (assert (null *events*)))
             (assert (= 42 (dispatch 42)))))
      (when hook (remove-method #'miricl-mop:compute-effective-method hook))))
  t)

(defun check-transitions ()
  (check-invalid)
  (dolist (action '(:before-next :after-next))
    (let ((*action* action) (*events* nil))
      (assert (handler-case (progn (dispatch 42) nil) (error () t)))
      (assert (not (member :no-next *events*)))))
  (let ((*events* nil))
    (assert (handler-case (progn (dispatch 9 :unknown t) nil) (program-error () t)))
    (assert (null *events*)))
  (let ((*events* nil) (*action* :exit))
    (assert (eq (catch 'leave (dispatch 42)) :escaped))
    (assert (equal (reverse *events*) '((:before nil nil) :integer))))
  (let ((*events* nil) (*action* :replace))
    (assert (equal (multiple-value-list (dispatch 42 :aux 7))
                   '(42 (:aux 7) nil 3 4 5 6 7 :last)))
    (assert (equal (reverse *events*) '((:before 7 t) :integer :base :after :replacement)))
    (assert (equal (multiple-value-list (dispatch 10)) '(:new (10)))))
  (check-held))
