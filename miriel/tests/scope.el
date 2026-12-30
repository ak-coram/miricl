;;; Deliberately omit the binding declaration to test the file default.
(let ((miriel-test-x 10))
  (let ((bump (lambda () (setq miriel-test-x (1+ miriel-test-x)))))
    (list (let ((miriel-test-x 20)) (funcall bump)) miriel-test-x)))
