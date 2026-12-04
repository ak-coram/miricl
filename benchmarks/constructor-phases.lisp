(in-package :cl-bench.clos)

(defvar *measure-ring* (make-array 8))
(defvar *measure-classes* (make-array 5))
(defvar *measure-class-objects* (make-array 5))
(defvar *measure-keys* (make-array 5))
(defvar *measure-simple* 'a-derived-class)
(defvar *measure-key* :attribute-one)
(defvar *measure-simple-class*)
(defvar *measure-calls* 0)
(defvar *measure-forms* 0)
(defclass measure-plain () ((one :initarg :attribute-one) (two)))
(defclass measure-typed () ((one :initarg :attribute-one :type string) (two :type integer)))
(defclass measure-constant () ((one :initarg :attribute-one) (two :initform 42)))
(defclass measure-computed () ((one :initarg :attribute-one) (two :initform (list (incf *measure-forms*)))))
(defclass measure-hook (a-derived-class) ())
(defmethod initialize-instance :after ((x measure-hook) &key)
  (incf *measure-calls*)
  (incf (attribute-two x)))

(defun measure-setup (ordinary)
  (setq *measure-simple-class* (find-class 'a-derived-class))
  (when ordinary
    (unless (find-class (make-class-name 10 0) nil) (run-defclass))
    (dotimes (w 5)
      (setf (aref *measure-classes* w) (make-class-name 10 w)
            (aref *measure-class-objects* w) (find-class (make-class-name 10 w))
            (aref *measure-keys* w) (make-initarg-name 10 w))))
  t)

;; The ring makes every returned object escape and retains independent instances.
(defmacro measure-driver (name expression)
  `(defun ,name (n)
     (let ((ring *measure-ring*))
       (dotimes (i n) (setf (aref ring (logand i 7)) ,expression)))
     n))

(measure-driver measure-floor i)
(measure-driver measure-literal
  (make-instance 'a-derived-class :attribute-one "The first attribute"))
(measure-driver measure-symbol
  (make-instance *measure-simple* *measure-key* "The first attribute"))
(measure-driver measure-class
  (make-instance *measure-simple-class* *measure-key* "The first attribute"))
(measure-driver measure-allocate
  (allocate-instance *measure-simple-class* :attribute-one "The first attribute"))
(measure-driver measure-shared
  (let ((x (allocate-instance *measure-simple-class* :attribute-one "The first attribute")))
    (shared-initialize x t :attribute-one "The first attribute") x))
(measure-driver measure-init
  (let ((x (allocate-instance *measure-simple-class* :attribute-one "The first attribute")))
    (initialize-instance x :attribute-one "The first attribute") x))
(measure-driver measure-ready
  (make-instance 'measure-plain :attribute-one "The first attribute"))
(measure-driver measure-typed-only
  (make-instance 'measure-typed :attribute-one "The first attribute"))
(measure-driver measure-constant-only
  (make-instance 'measure-constant :attribute-one "The first attribute"))
(measure-driver measure-computed-form
  (make-instance 'measure-computed :attribute-one "The first attribute"))
(measure-driver measure-after
  (make-instance 'measure-hook :attribute-one "The first attribute"))

;; W spans each width equally as in MAKE-INSTANCES. The registered caller also
;; evaluates MAKE-ATTRIBUTE-NAME in the discarded backquoted form.
(defmacro measure-width-driver (name expression &optional (sink (quote *instances*)))
  `(defun ,name (groups)
      (dotimes (i groups)
        (dotimes (w 5) (setf (aref ,sink w) ,expression)))
      groups))
(measure-width-driver measure-width-names
  (progn (make-class-name 10 w) (make-initarg-name 10 w) (make-attribute-name 10 w)) *measure-ring*)
(measure-width-driver measure-width-computed
  (let ((instance (make-instance (make-class-name 10 w) (make-initarg-name 10 w) 42)))
    (make-attribute-name 10 w) instance))
(measure-width-driver measure-width-symbol
  (make-instance (aref *measure-classes* w) (aref *measure-keys* w) 42))
(measure-width-driver measure-width-class
  (make-instance (aref *measure-class-objects* w) (aref *measure-keys* w) 42))

(defun measure-verify (worker n)
  (cond ((eq worker 'measure-width-names)
         (dotimes (w 5) (assert (eq (aref *measure-ring* w) (make-attribute-name 10 w)))))
        ((member worker '(measure-width-computed measure-width-class measure-width-symbol))
         (dotimes (w 5)
           (let ((object (aref *instances* w)))
             (assert (eq (class-of object) (aref *measure-class-objects* w)))
             (assert (= 43 (slot-value object (make-attribute-name 10 w))))
             (loop for d from 2 to 9 do
               (loop for parent from w below 5 do
                 (assert (= (1+ (* d parent)) (slot-value object (make-attribute-name d parent)))))))))
        ((eq worker 'measure-floor) (assert (= (aref *measure-ring* (logand (1- n) 7)) (1- n))))
        (t
         (let* ((class (case worker (measure-ready 'measure-plain) (measure-typed-only 'measure-typed)
                         (measure-constant-only 'measure-constant) (measure-computed-form 'measure-computed)
                         (measure-after 'measure-hook) (otherwise 'a-derived-class)))
                (local (member worker '(measure-ready measure-typed-only measure-constant-only measure-computed-form)))
                (first (if local 'one 'attribute-one)) (second (if local 'two 'attribute-two)))
           (dotimes (i (min n 8))
             (let ((x (aref *measure-ring* i)))
               (assert (eq (class-of x) (find-class class)))
               (when (> i 0) (assert (not (eq x (aref *measure-ring* (1- i))))))
               (if (eq worker 'measure-allocate)
                   (assert (and (not (slot-boundp x first)) (not (slot-boundp x second))))
                   (progn
                     (assert (string= (slot-value x first) "The first attribute"))
                     (case worker
                       ((measure-ready measure-typed-only) (assert (not (slot-boundp x second))))
                       (measure-computed-form
                        (let ((serial (car (slot-value x second))))
                          (assert (= serial (1+ (+ i (* 8 (floor (- n 1 i) 8))))))))
                       (otherwise (assert (= (slot-value x second) (if (eq worker 'measure-after) 43 42))))))))))
         (assert (= *measure-calls* (if (eq worker 'measure-after) n 0)))
         (assert (= *measure-forms* (if (eq worker 'measure-computed-form) n 0)))))
  t)

(defun measure-run (worker n)
  (setq *measure-calls* 0 *measure-forms* 0)
  (let ((start (get-internal-real-time)))
    (assert (= n (funcall worker n)))
    (let ((elapsed (- (get-internal-real-time) start)))
      (measure-verify worker n)
      (format t "~&PHASE|~A|~D|~D|~D|~D|~D~%" worker n elapsed internal-time-units-per-second
              *measure-calls* *measure-forms*)
      elapsed)))

(defvar *measure-small-list*
  '(measure-floor measure-ready measure-typed-only measure-constant-only measure-literal
    measure-symbol measure-class measure-allocate measure-shared measure-init measure-computed-form measure-after))
(defvar *measure-ordinary-list* '(measure-width-names measure-width-computed measure-width-symbol measure-width-class))

(defun measure-matrix (ordinary &optional (rounds 3) (budget 80))
  (let* ((workers (if ordinary *measure-ordinary-list* *measure-small-list*))
         (target (max 1 (ceiling (* internal-time-units-per-second budget) 1000)))
         (counts nil))
    (dolist (worker workers)
      (assert (compiled-function-p (fdefinition worker)))
      (let ((n 8))
        (loop for elapsed = (measure-run worker n)
              until (or (>= elapsed target) (>= n 8388608))
              do (setf n (* n (min 8 (max 2 (ceiling target (max 1 elapsed)))))))
        (push (cons worker n) counts)))
    (dotimes (round rounds)
      (format t "~&ROUND|~D~%" round)
      (dolist (worker (if (oddp round) (reverse workers) workers))
        (measure-run worker (cdr (assoc worker counts)))))
    t))

(defun run-constructor-phases (ordinary)
  (measure-setup ordinary)
  (dolist (worker (if ordinary *measure-ordinary-list* *measure-small-list*))
    (measure-run worker 9))
  (measure-matrix ordinary))
