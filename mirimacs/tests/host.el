;;; Target selection and runtime host after application restore.  -*- lexical-binding: t; -*-
(let ((selected (miriel-target-case (:node :node) (:browser :browser))))
  (unless (and (eq (miriel-build-target) selected)
               (eq (miriel-host-kind) selected)
               (not (libxml-available-p))
               (not (treesit-available-p))
               (natnump gc-cons-threshold)
               (floatp gc-cons-percentage)
               (stringp user-mail-address)
               (equal (getenv "HOME") (expand-file-name "~"))
               (equal etags-program-name "etags")
               (miriel-target-case
                (:node (and (getenv "PATH") exec-path
                            (equal (expand-file-name "~/.mirimacs.d/") user-emacs-directory)))
                (:browser (and (null (getenv "PATH")) (null exec-path)
                               (equal (expand-file-name "~/.emacs.d/") user-emacs-directory)
                               (file-directory-p user-emacs-directory)
                               (condition-case err
                                   (progn (call-process "git" nil nil nil "--version") nil)
                                 (file-missing
                                  (string-match-p "Subprocesses" (error-message-string err))))))))
    (error "Target selection or restored environment failed"))
  selected)
