;;; A source label alone cannot identify a packaged library.
(defun cl-values-list (xs) (list 'mine xs))
(provide 'cl-lib)
(provide 'cl-lib)
(funcall (symbol-function 'cl-values-list) '(a b))
