;;; Exercise successful re-entry and both guards in a single session.
;; Keep the provided test feature local in both binding modes.
(defvar features)
(defvar miriel-test-load-count 0)
(defvar miriel-test-load-kind nil)
(let ((features features)
      (read-symbol-shorthands '(("miriel-r/" . "miriel-outer-"))))
  (dolist (kind '(load require))
    (let ((miriel-test-load-kind kind) (miriel-test-load-count 0))
      (unless (and (condition-case err
                       (progn
                         (if (eq kind 'load)
                             (load "recursive-library" nil t)
                           (require 'miriel-test-recursive "recursive-library"))
                         nil)
                     (error (eq (car err) 'error)))
                   (= miriel-test-load-count 4)
                   (not (featurep 'miriel-test-recursive))
                   (eq (read "miriel-r/item") 'miriel-outer-item))
        (error "Failed to unwind recursive %s" kind))))
  (let ((miriel-test-load-count 0))
    (unless (and (eq (require 'miriel-test-recursive "recursive-library") 'miriel-test-recursive)
                 (= miriel-test-load-count 2)
                 (eq (read "miriel-r/item") 'miriel-outer-item))
      (error "Recursive require did not recover"))))
'recursive-ok
