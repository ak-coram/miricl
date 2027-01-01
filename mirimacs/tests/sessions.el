;;; Explicit session assignment and teardown.  -*- lexical-binding: t; -*-

(require 'sesman)
(require 'inf-lisp)
(defvar mirimacs-test-evaluated)
(let ((page (generate-new-buffer "*session page*"))
      (el-repl (generate-new-buffer "*page Elisp*"))
      (cl-repl (generate-new-buffer "*page CL*"))
      (first (generate-new-buffer "caller.el"))
      (second (generate-new-buffer "caller.lisp"))
      (external (generate-new-buffer "*external*"))
      (mirimacs-test-evaluated nil)
      el-session cl-session)
  (unwind-protect
      (progn
        (with-current-buffer first
          (emacs-lisp-mode)
          (unless (and (eq (sesman-get-system) 'mirimacs-elisp)
                       (equal (car (sesman-current-session sesman-system)) "miriel")
                       (eq (key-binding (kbd "C-c C-s b")) 'sesman-link-with-buffer)
                       (eq (key-binding (kbd "C-c C-s w")) 'sesman-browser))
            (error "Missing Elisp image session or Sesman keys"))
          (save-window-excursion
            (call-interactively #'sesman-info)
            (call-interactively (key-binding (kbd "C-c C-s w")))
            (let ((browser (get-buffer "*sesman mirimacs-elisp browser*")))
              (unwind-protect
                  (unless (and browser
                               (with-current-buffer browser
                                 (and (derived-mode-p 'sesman-browser-mode)
                                      (string-match-p "miriel" (buffer-string)))))
                    (error "Missing editor image in the Sesman browser"))
                (when browser (kill-buffer browser))))))
        (with-current-buffer second
          (lisp-mode)
          (setq-local inferior-lisp-buffer external)
          (unless (and (eq (sesman-get-system) 'mirimacs-common-lisp)
                       (equal (car (sesman-current-session sesman-system)) "miricl")
                       (eq (key-binding (kbd "C-c C-s u")) 'sesman-unlink))
            (error "Missing CL image session or Sesman keys")))
        (with-current-buffer page
          (setq el-session (mirimacs--register-page-session
                            'mirimacs-elisp el-repl #'ignore
                            (lambda (text dialect)
                              (setq mirimacs-test-evaluated (list text dialect))))
                cl-session (mirimacs--register-page-session 'mirimacs-common-lisp cl-repl #'ignore)))
        (with-current-buffer first
          (unless (and (null (sesman-current-links sesman-system))
                       (eq (cadr (sesman-current-session sesman-system)) 'image))
            (error "A page took over an unlinked file"))
          (sesman-link-with-buffer nil el-session)
          (unless (and (eq (sesman-current-session sesman-system) el-session)
                       (eq (key-binding (kbd "C-x C-e")) 'mirimacs--page-eval-last-sexp))
            (error "Link did not route Elisp evaluation"))
          (insert "(test-page)")
          (call-interactively (key-binding (kbd "C-x C-e")))
          (unless (equal mirimacs-test-evaluated (list "(test-page)" lexical-binding))
            (error "Wrong expression or dialect %S" mirimacs-test-evaluated))
          (sesman-unlink (sesman-current-links sesman-system))
          (unless (eq (key-binding (kbd "C-x C-e")) 'eval-last-sexp)
            (error "Unlink did not restore ordinary Elisp evaluation"))
          (sesman-link-with-buffer nil el-session))
        (with-current-buffer second
          (unless (eq inferior-lisp-buffer external) (error "Displaced an unrelated Lisp"))
          (sesman-link-with-buffer nil cl-session)
          (unless (eq inferior-lisp-buffer cl-repl) (error "Did not select the linked inferior Lisp")))
        (with-temp-buffer
          (setq-local sesman-system 'foreign)
          (lisp-mode)
          (unless (eq sesman-system 'foreign) (error "Overrode another session provider")))
        (kill-buffer el-repl)
        (with-current-buffer first
          (unless (and (eq (cadr (sesman-current-session sesman-system)) 'image)
                       (null mirimacs--page-eval))
            (error "Dead Elisp REPL retained a source buffer")))
        (kill-buffer page)
        (with-current-buffer second
          (unless (and (eq inferior-lisp-buffer external)
                       (null (sesman-current-links sesman-system))
                       (eq (cadr (sesman-current-session sesman-system)) 'image))
            (error "Dead page did not release its CL source buffer"))
          (fundamental-mode)
          (when sesman-system (error "CL session leaked across a mode change"))))
    (dolist (buffer (list first second page cl-repl el-repl external))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))
'sessions-ok
