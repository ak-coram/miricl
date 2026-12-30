;;; Exercise both the file default and an explicit lexical binding.
(fmakunbound 'miriel-test-later)
(fmakunbound 'miriel-test-unbound-call)
(defvar miriel-test-fluid 0)

(defun miriel-test-before (x)
  (let ((n x) (miriel-test-fluid x))
    (miriel-test-later n (signal 'error '("Evaluated macro syntax")))
    (list n miriel-test-fluid)))
(defun miriel-test-before-fn (n) (miriel-test-unbound-call (1+ n)))

(setq miriel-test-saved (symbol-function 'miriel-test-before))
(setq miriel-test-first
      (condition-case err (miriel-test-before 40)
        (void-function (car err))))
(let ((n 14))
  (setq miriel-test-held #'(lambda () (miriel-test-later n nil) n)))
(setq miriel-test-env (list (cons 'm 19))
      miriel-test-other (eval '(lambda () (miriel-test-later m nil) m)
                              miriel-test-env))

(defmacro miriel-test-later (place _unused)
  (list 'setq place (list '1+ place) 'miriel-test-fluid (list '1+ place)))
(fset 'miriel-test-unbound-call #'1+)

(list miriel-test-first
      (miriel-test-before 40)
      (funcall miriel-test-saved 41)
      (eq miriel-test-saved (symbol-function 'miriel-test-before))
      miriel-test-fluid
      (miriel-test-before-fn 40)
      (progn (fset 'miriel-test-unbound-call #'1-) (miriel-test-before-fn 40))
      (let ((n 5) (miriel-test-fluid 0))
        (list (funcall miriel-test-held) n
              (funcall miriel-test-other) (cdr (car miriel-test-env)))))
