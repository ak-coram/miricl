;;; A source label alone cannot identify a packaged library.
(defun cl-values-list (xs) (list 'mine xs))
(let ((fn (symbol-function 'cl-values-list)))
  ;; The source signature remains accessible even after compilation.
  (let* ((args (aref fn 0)) (tail (cdr args)))
    (unwind-protect
        (progn
          (setcdr args args)
          (unless (condition-case nil (progn (subr-type fn) nil) (circular-list t))
            (error "Accepted a cyclic argument list")))
      (setcdr args tail)))
  (unless (and (native-comp-function-p fn) (interpreted-function-p fn) (closurep fn)
               (not (byte-code-function-p fn))
               (equal (subr-type fn) '(function (t) t))
               (equal (aref fn 1) '((list 'mine xs))))
    (error "Native source submission lost its inspectable definition")))
(provide 'cl-lib)
(provide 'cl-lib)
(funcall (symbol-function 'cl-values-list) '(a b))
