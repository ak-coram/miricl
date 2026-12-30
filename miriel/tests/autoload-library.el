;;; Macro to load from a separate file.  -*- lexical-binding: t; -*-
(when (and (boundp 'miriel-test-load-hook) miriel-test-load-hook)
  (require 'miriel-test-dependency "/autoload-dependency")
  (defalias 'miriel-test-prior (lambda () 'new))
  (if (eq miriel-test-load-hook 'cycle)
      (fset 'miriel-test-link 'miriel-test-prior)
    (fset miriel-test-load-hook (lambda () 'saved)))
  (provide 'miriel-test-incomplete)
  (error "Failed on purpose"))

(defmacro miriel-test-autoload (n _ignored)
  (list '1+ n))
