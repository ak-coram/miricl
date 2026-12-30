;;; Re-entry can complete after the inner provide.  -*- lexical-binding: nil; -*-
(setq miriel-test-load-count (1+ miriel-test-load-count))
(unless (eq (read "miriel-r/item") 'miriel-r/item)
  (error "Inherited caller's shorthands"))
(cond ((eq miriel-test-load-kind 'load) (load load-file-name nil t t))
      ((or (eq miriel-test-load-kind 'require) (< miriel-test-load-count 2))
       (require 'miriel-test-recursive load-file-name))
      (t (provide 'miriel-test-recursive)))
