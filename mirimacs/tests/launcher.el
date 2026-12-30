;;; Load through -L and a path containing spaces.  -*- lexical-binding: t; -*-
(defun mirimacs-test-launch ()
  (interactive)
  (unless (and noninteractive
               (equal (car load-path) (expand-file-name "lib one"))
               (equal (cadr load-path) (expand-file-name "lib two"))
               (equal (car (last load-path)) (expand-file-name "last"))
               (equal user-emacs-directory (expand-file-name "conf/"))
               (js-invoke (js-get (js-global "process") "execArgv") "includes" "--no-warnings"))
    (error "Wrong launch environment"))
  (princ "loaded "))
(provide 'mirimacs-test-launch)
