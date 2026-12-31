;;; Batch termination must not return to Lisp cleanups.  -*- lexical-binding: t; -*-
(defun mirimacs-test-failing-hook () (error "Failed exit hook"))
(let ((kill-emacs-hook
       (list #'mirimacs-test-failing-hook
             (lambda ()
               (unless (memq #'mirimacs-test-failing-hook kill-emacs-hook)
                 (princ "hook"))))))
  (unwind-protect (kill-emacs 18)
    (princ "cleanup")
    (kill-emacs 2)))
