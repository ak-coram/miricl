;;;; Ignored operands still cross the checked scalar native call boundary.
(in-package :miricl-compiler)

;; The fixed adapters must retain a SLOT-UNBOUND transfer or value group,
;; including a NIL primary, without retrying a completed read.
(defstruct (soundness-cell (:constructor soundness-cell (&aux data))) data)
(defvar *soundness-missing* nil)
(defmethod slot-unbound (class (object soundness-cell) name)
  (declare (ignore class name))
  (if *soundness-missing* (funcall *soundness-missing*) (values nil object)))

(let ((tail (compile-native '(lambda (reader object) (funcall reader object))))
      (object (soundness-cell))
      (visits 0))
  (flet ((read-data ()
           (multiple-value-list (funcall tail #'soundness-cell-data object))))
    (let ((*soundness-missing* (lambda () (incf visits) (values nil 42))))
      (assert (eq :left
                  (catch 'leave
                    (let ((*soundness-missing* (lambda () (incf visits) (throw 'leave :left))))
                      (read-data)))))
      (assert (equal (read-data) '(nil 42))))
    (let ((*soundness-missing* (lambda () (incf visits) (values))))
      (assert (null (read-data))))
    (assert (= visits 3))))

(defparameter *soundness-scalar-workers*
  (map 'vector #'compile-native
       '((lambda ()
           (declare (optimize (debug 1) (safety 1))) 42)
         (lambda (a)
           (declare (ignore a) (optimize (debug 1) (safety 1))) 42)
         (lambda (a b)
           (declare (ignore a b) (optimize (debug 1) (safety 1))) 42)
         (lambda (a b c)
           (declare (ignore a b c) (optimize (debug 1) (safety 1))) 42)
         (lambda (a b c d)
           (declare (ignore a b c d) (optimize (debug 1) (safety 1))) 42))))
(values)

(defparameter *soundness-scalar-values*
  (compile-native
    '(lambda (a b c d)
       (declare (ignore b c) (optimize (debug 1)))
       (if a (values d nil a) (values)))))

(defparameter *soundness-packet-values*
  (compile-native
    '(lambda (a b c d e)
       (declare (ignore b c d) (optimize (debug 1)))
       (if a (values e nil a) (values)))))

(defparameter *soundness-packet-choice*
  (compile-native
    '(lambda (a b c d e)
       (declare (ignore c d) (optimize (debug 1)))
       (if (eq a b) e b))))

(defun make-soundness-last-argument (arity)
  (let ((ignored (loop repeat (1- arity) collect (gensym))))
    (compile-native
      `(lambda (,@ignored result)
         (declare (ignore ,@ignored) (optimize (debug 1)))
         result))))

(defun soundness-forwarded-second (owner bound &rest others)
  (declare (ignore owner others))
  bound)

(defun make-soundness-shared-forwarder (arity)
  (let ((parameters (loop repeat arity collect (gensym))))
    (compile-native
      `(lambda ,parameters
         (declare (notinline soundness-forwarded-second) (optimize (debug 0)))
         (setf (elt ,(first parameters) 1) nil)
         (soundness-forwarded-second ,@parameters)))))

(defun check-wide-native-calls ()
  ;; A computed call captures the designator first and evaluates even the
  ;; ignored operand once. Nested calls supply only their primary values.
  (let ((caller (compile-native
                  '(lambda (observe)
                     (declare (optimize (safety 1)))
                     (multiple-value-list
                       (funcall (funcall observe :function)
                                (funcall observe :first) (funcall observe :ignored)
                                (funcall observe :third) (funcall observe :last))))))
        (worker (compile-native
                  '(lambda (a b c d)
                     (declare (ignore b))
                     (values d c a))))
        (events nil))
    (flet ((observe (key)
             (push key events)
             (case key
               (:function worker)
               (:first (values 17 :extra))
               (:third (values))
               (otherwise key))))
      (assert (equal (funcall caller #'observe) '(:last nil 17)))
      (assert (equal (reverse events) '(:function :first :ignored :third :last)))))
  (dolist (arity '(5 8 16 17) t)
    (let* ((parameters (loop repeat arity collect (gensym)))
           (arguments (loop for index below arity collect index))
           (last (car (last parameters)))
           (worker (compile-native
                     `(lambda ,parameters
                        (declare (optimize (debug 1)))
                        (values ,last ,(first parameters)))))
           (caller (compile-native
                     `(lambda (worker)
                        (declare (optimize (debug 1)))
                        (multiple-value-list (funcall worker ,@arguments)))))
           (tail (compile-native
                   `(lambda (worker)
                      (declare (optimize (debug 1)))
                      (funcall worker ,@arguments))))
           (expected (list (1- arity) 0)))
      (assert (equal expected (multiple-value-list (apply worker arguments))))
      (assert (equal expected (funcall caller worker)))
      (assert (equal expected (multiple-value-list (funcall tail worker))))
      (assert (equal (list arguments) (funcall caller #'list)))
      (assert (handler-case (progn (apply worker (cdr arguments)) nil)
                (program-error () t)))
      (assert (equal expected (funcall caller worker)))))
  (let ((collect (compile-native
                   '(lambda (worker)
                      (multiple-value-list (funcall worker :first nil :third :key :last)))))
        (project (compile-native
                   '(lambda (worker)
                      (multiple-value-bind (a b c d e)
                          (funcall worker :first nil :third :key :last)
                        (list a b c d e)))))
        (five (compile-native
                '(lambda (a b c d e) (declare (optimize (debug 0))) (values a b c d e))))
        (none (compile-native
                '(lambda (a b c d e) (declare (ignore a b c d e) (optimize (debug 0))) (values))))
        (one (compile-native
               '(lambda (a b c d e) (declare (ignore a b c d e) (optimize (debug 0))) nil))))
    (assert (handler-case (progn (funcall collect (compile-native '(lambda (a) a))) nil)
              (program-error () t)))
    (assert (equal (funcall project five) '(:first nil :third :key :last)))
    (assert (null (funcall collect none)))
    (assert (equal (funcall collect one) '(nil)))
    (assert (equal (funcall collect five) '(:first nil :third :key :last))))
  ;; An escaping closure and its lexical recursive worker share the wide ABI.
  (let ((worker (funcall
                  (compile-native
                    '(lambda (captured)
                       (declare (optimize (debug 1)))
                       (labels ((step (n a b c d e f g h i j k l m p q)
                                  (if (zerop n)
                                      (values captured a q)
                                      (step (1- n) a b c d e f g h i j k l m p q))))
                         #'step)))
                  :captured)))
    (assert (equal '(:captured 1 15)
                   (multiple-value-list
                     (funcall worker 100000 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)))))
  ;; The compiled entry uses the highest operand bit in the wide usage mask.
  (let* ((unit (compile-to-hir
                 '(lambda (a b c d e f g h i j k l m n o p)
                    (declare (ignore a b c d e f g h i j k l m n o) (optimize (debug 1)))
                    p)))
         (entry (first (hir-unit-functions unit))))
    (multiple-value-bind (bytes literals) (emit-native-module unit :entries (list entry))
      (let ((worker (compiler-primitive 17 (cons bytes 0) (first literals) nil)))
        (assert (= 16 (funcall worker 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))))))
  ;; Computed tail calls preserve the full result group across deep recursion.
  (let ((worker (compile-native
                  '(lambda (self n result)
                     (declare (optimize (safety 1) (debug 1)))
                     (if (zerop n)
                         (case result
                           (:none (values))
                           (:one nil)
                           (t (values result nil 3 4 5 6)))
                         (funcall self self (1- n) result)))))
        (collect (compile-native
                   '(lambda (fn n result)
                      (declare (optimize (safety 1)))
                      (multiple-value-list (funcall fn fn n result))))))
    (assert (equal (funcall collect worker 100000 :many) '(:many nil 3 4 5 6)))
    (assert (null (funcall collect worker 0 :none)))
    (assert (equal (funcall collect worker 0 :one) '(nil))))
  ;; A zero-value group contributes no argument. A single NIL contributes one.
  (let ((collect (compile-native
                   '(lambda (fn)
                      (declare (optimize (safety 1)))
                      (list (multiple-value-call fn)
                            (multiple-value-call fn :first nil :last)
                            (multiple-value-call fn :first (values) :last)
                            (multiple-value-call fn :first (values nil :middle) :last))))))
    (assert (equal (funcall collect #'list)
                   '(nil (:first nil :last) (:first :last) (:first nil :middle :last)))))
  ;; A wide call can forward one value through an indirect tail position.
  (let ((worker (compile-native
                  '(lambda (n self a b c)
                     (declare (optimize (debug 1)))
                     (if (zerop n) (+ a b c)
                         (funcall self (1- n) self a b c))))))
    (assert (= 42 (funcall worker 100000 worker 12 14 16))))
  ;; Body sharing must keep equal narrow and wide bodies callable through
  ;; both closure attachment and bundle entry installation.
  (let ((source '(lambda ()
                   (declare (optimize (debug 0)))
                   (list (lambda (a) (declare (ignore a)) :same)
                         (lambda (a b c d e) (declare (ignore a b c d e)) :same)))))
    (flet ((check (narrow wide)
             (assert (eq (funcall narrow nil) :same))
             (assert (eq (funcall wide nil nil nil nil nil) :same))))
      (apply #'check (funcall (compile-native source)))
      (let* ((unit (compile-to-hir source))
             (entries (sort (copy-list (rest (hir-unit-functions unit))) #'< :key #'native-fixed-arity)))
        (multiple-value-bind (bytes literals) (emit-native-module unit :entries entries)
          (apply #'check (loop for pool in literals for index from 0
                               collect (compiler-primitive 17 (cons bytes index) pool nil)))))))
  t)
(values)
