;;; A successful nested require in a library that later fails.
(defun miriel-test-dependency-hook () 'installed)
(provide 'miriel-test-dependency)
