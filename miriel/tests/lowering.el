;;; Core forms crossing the HIR boundary.  -*- lexical-binding: t; -*-

(defmacro miriel-test-with (name init &rest body)
  `(let ((,name ,init)) ,@body))

(defun miriel-test-sum (n)
  (if (= n 0) 0 (+ n (miriel-test-sum (1- n)))))

(defun miriel-test-args (x &optional y &rest z) (list x y z))
(defvar miriel-test-special 7)
(defvar miriel-test-special (signal 'unexpected-init nil))
(defun miriel-test-read-special () miriel-test-special)
(defvar miriel-test-declared)
(makunbound 'miriel-test-declared)

(let ((x 10)
      (env (list (cons 'n 8)))
      (state nil))
  (list
   (miriel-test-with i 0
     (while (< i 5) (setq i (1+ i)))
     (miriel-test-sum i))
   (let ((x 20) (y x)) (list x y))
   (let* ((x 20) (y x)) (list x y))
   (miriel-test-args 1)
   (apply #'miriel-test-args '(1 2 3 4))
   (condition-case err (miriel-test-args)
     (wrong-number-of-arguments (car err)))
   (let ((miriel-test-special 11)) (miriel-test-read-special))
   (miriel-test-read-special)
   (let ((miriel-test-declared 12))
     (defvar miriel-test-declared 37)
     miriel-test-declared)
   miriel-test-declared
   (let ((guest-outer 4))
     (defvar guest-outer)
     (let ((guest-outer 6)) (list guest-outer (symbol-value 'guest-outer))))
   (let ((inc (eval '(lambda () (setq n (1+ n))) env)))
     (list (funcall inc) (funcall inc) (cdr (car env))))
   (catch 'found
     (unwind-protect (throw 'found 'yes)
       (setq state 'clean)))
   state
   (condition-case e (signal 'error '(42))
     ((error arith-error) (car (cdr e))))
   (condition-case result (+ 40 1)
     (:success (1+ result)))
   (let ((v (list 'x)))
     (setcdr v v)
     (condition-case nil (eval (list 'let v))
       (error 'rejected)))
   (let ((x 0))
     (list (and nil (setq x 99)) (or 3 (setq x 99)) x))
   (cond ((+ 1 1)))
   (progn
     (fset 'miriel-test-update #'1+)
     (list (miriel-test-update (progn (fset 'miriel-test-update #'1-) 3))
           (miriel-test-update 3)))))
