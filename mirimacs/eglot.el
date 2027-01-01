;;; Use the editor's embedded language servers.  -*- lexical-binding: t; -*-

(defconst mirimacs--eglot-contacts
  '(((emacs-lisp-mode :language-id "elisp")
     eglot-lsp-server :process mirimacs--elisp-lsp-process)
    ((lisp-mode :language-id "common-lisp")
     eglot-lsp-server :process mirimacs--common-lisp-lsp-process)))

(with-eval-after-load 'eglot
  ;; Existing user associations take precedence.
  (dolist (contact mirimacs--eglot-contacts)
    (add-to-list 'eglot-server-programs contact t)))

(defun mirimacs--eglot-project (_directory)
  ;; Each embedded server indexes open buffers and live definitions across
  ;; the editor. Use the existing virtual directory as its shared identity
  ;; so a file at / cannot accidentally match a different transient project.
  (when (and eglot-lsp-context (not project-current-directory-override)
             (member (cdr (eglot--lookup-mode major-mode))
                     (mapcar #'cdr mirimacs--eglot-contacts)))
    '(transient . "/.mirimacs/")))

(defun mirimacs--eglot-ensure ()
  "Connect interactive Emacs Lisp and Common Lisp files to Eglot."
  (when (and after-init-time buffer-file-name (not noninteractive)
             (memq major-mode '(emacs-lisp-mode lisp-mode)))
    (require 'eglot)
    ;; Preserve explicit project backends and workspace preferences.
    (when (equal project-find-functions '(project-try-vc))
      (add-hook 'project-find-functions #'mirimacs--eglot-project nil t))
    (eglot-ensure)))

(add-hook 'emacs-lisp-mode-hook #'mirimacs--eglot-ensure)
(add-hook 'lisp-mode-hook #'mirimacs--eglot-ensure)
