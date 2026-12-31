;;; A source label alone cannot identify a packaged library.
(defun cl-values-list (xs) (list 'mine xs))
(let ((fn (symbol-function 'cl-values-list)))
  (unless (and (interpreted-function-p fn) (closurep fn)
               (not (or (compiled-function-p fn) (native-comp-function-p fn))))
    (error "A source submission acquired native file metadata")))
(provide 'cl-lib)
(provide 'cl-lib)
(funcall (symbol-function 'cl-values-list) '(a b))
