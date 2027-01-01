;;; Mirimacs image and live page sessions.  -*- lexical-binding: t; -*-

(require 'sesman)
(require 'sesman-browser)

(defvar sesman-post-command-hook nil)
(defvar inferior-lisp-buffer)
(defvar-local mirimacs--session nil "Explicit Sesman link applied in this source buffer.")
(defvar-local mirimacs--session-target nil)
(defvar-local mirimacs--page-token nil)
(defvar-local mirimacs--page-lsp nil)
(defvar-local mirimacs--page-eval nil)
(defvar-local mirimacs--page-sessions nil)

(defun mirimacs--register-image (system name)
  ;; Registration normally links the current context as a side effect.
  ;; The image is available everywhere without an explicit assignment.
  (let ((sesman-links-alist nil) (sesman-post-command-hook nil))
    (or (sesman-session system name)
        (sesman-register system (list name 'image)))))

(defun mirimacs--session-info (system session)
  (if (bufferp (cadr session))
      (list :objects (cdr session))
    (let ((repl (if (eq system 'mirimacs-elisp)
                    (get-buffer "*ielm*")
                  (when (process-live-p mirimacs--lisp-process)
                    (process-buffer mirimacs--lisp-process)))))
      (list :objects (list (or repl "Editor image"))))))

(defun mirimacs--session-open (system)
  (let* ((session (sesman-current-session system))
         (target (cadr session)))
    (cond ((bufferp target) (pop-to-buffer target))
          ((eq system 'mirimacs-elisp) (ielm))
          (t (miricl)))
    session))

(defun mirimacs--session-quit (system session)
  ;; Upstream sesman-quit unregisters before invoking the provider.
  (if (eq (cadr session) 'image)
      (progn
        (mirimacs--register-image system (car session))
        (message "The editor image runs until Mirimacs exits"))
    (mirimacs--unregister-page-session system session)))

(defmacro mirimacs--define-sessions (system name)
  `(progn
     ;; Never let a page receive code from another file just because the
     ;; two files share a directory or version-control root.
     (cl-defmethod sesman-context-types ((_system (eql ,system))) '(buffer))
     (cl-defmethod sesman-friendly-session-p ((_system (eql ,system)) session)
       (eq (cadr session) 'image))
     (cl-defmethod sesman-session-info ((system (eql ,system)) session)
       (mirimacs--session-info system session))
     (cl-defmethod sesman-start-session ((system (eql ,system)))
       (mirimacs--session-open system))
     (cl-defmethod sesman-quit-session ((system (eql ,system)) session)
       (mirimacs--session-quit system session))
     (cl-defmethod sesman-restart-session ((_system (eql ,system)) _session)
       (user-error "The editor or page owns this runtime"))
     (mirimacs--register-image ',system ,name)))

(mirimacs--define-sessions mirimacs-elisp "miriel")
(mirimacs--define-sessions mirimacs-common-lisp "miricl")

(defun mirimacs--session-restore-target ()
  (when mirimacs--session-target
    (when (eq inferior-lisp-buffer (car mirimacs--session-target))
      (if (cadr mirimacs--session-target)
          (setq inferior-lisp-buffer (cddr mirimacs--session-target))
        (kill-local-variable 'inferior-lisp-buffer)))
    (setq mirimacs--session-target nil)))

(defun mirimacs--session-sync ()
  ;; Sesman can operate on links from its browser as well as from a
  ;; source buffer.  Apply changes once, only to the affected buffers.
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (or mirimacs--session
                (and (memq major-mode '(emacs-lisp-mode lisp-interaction-mode lisp-mode))
                     (memq sesman-system '(mirimacs-elisp mirimacs-common-lisp))))
        (let ((session (and (memq sesman-system '(mirimacs-elisp mirimacs-common-lisp))
                            (car (sesman-sessions sesman-system t 'linked '(buffer))))))
          (unless (eq session mirimacs--session)
            (mirimacs--session-restore-target)
            (let* ((repl (and (bufferp (cadr session)) (cadr session)))
                   (lsp (and repl (buffer-local-value 'mirimacs--page-lsp repl))))
              (when (and session (eq sesman-system 'mirimacs-common-lisp))
                (require 'inf-lisp)
                (let ((target (or repl (mirimacs--lisp-buffer))))
                  (setq mirimacs--session-target
                        (cons target (cons (local-variable-p 'inferior-lisp-buffer)
                                           inferior-lisp-buffer)))
                  (setq-local inferior-lisp-buffer target)))
              (setq mirimacs--session session
                    mirimacs--page-eval (and repl (buffer-local-value 'mirimacs--page-eval repl)))
              (mirimacs--eglot-session
               (and lsp (buffer-local-value 'mirimacs--page-token repl)) lsp))))))))

(defun mirimacs--session-leave ()
  (when (memq sesman-system '(mirimacs-elisp mirimacs-common-lisp))
    ;; sesman-system is permanent-local.  Do not leave an editor system or
    ;; a dead link behind when changing to a different major mode.
    (let ((links (sesman-current-links sesman-system nil nil '(buffer)))
          (sesman-post-command-hook nil))
      (when links (sesman-unlink links)))
    (kill-local-variable 'sesman-system)))

(defun mirimacs--session-setup ()
  (when (and (null sesman-system)
             (memq major-mode '(emacs-lisp-mode lisp-interaction-mode lisp-mode)))
    (setq-local sesman-system (if (eq major-mode 'lisp-mode)
                                  'mirimacs-common-lisp 'mirimacs-elisp))
    (add-hook 'kill-buffer-hook #'mirimacs--session-leave nil t)
    (add-hook 'change-major-mode-hook #'mirimacs--session-leave nil t)))

(add-hook 'sesman-post-command-hook #'mirimacs--session-sync)
(add-hook 'emacs-lisp-mode-hook #'mirimacs--session-setup)
(add-hook 'lisp-mode-hook #'mirimacs--session-setup)
(dolist (map (list emacs-lisp-mode-map lisp-interaction-mode-map lisp-mode-map))
  (unless (lookup-key map (kbd "C-c C-s"))
    (define-key map (kbd "C-c C-s") sesman-map)))

(defun mirimacs--unregister-page-session (system session)
  (let* ((repl (cadr session))
         (token (and (buffer-live-p repl) (buffer-local-value 'mirimacs--page-token repl))))
    (when token
      (with-current-buffer repl (setq mirimacs--page-token nil))
      (when (eq (sesman-session system (car session)) session)
        (sesman-unregister system session))
      (mirimacs--session-sync)
      (mirimacs--eglot-close-session token))))

(defun mirimacs--end-page-sessions ()
  (let ((sessions mirimacs--page-sessions))
    (setq mirimacs--page-sessions nil)
    (dolist (entry sessions)
      (mirimacs--unregister-page-session (car entry) (cdr entry)))))

(defun mirimacs--register-page-session (system repl lsp &optional evaluate)
  "Register REPL for the current page until navigation or teardown.
LSP makes the session's language server pipe.  EVALUATE, for Emacs
Lisp, receives the source text and its lexical binding flag."
  (unless (and (memq system '(mirimacs-elisp mirimacs-common-lisp))
               (buffer-live-p repl) (not (eq repl (current-buffer)))
               (not (buffer-local-value 'mirimacs--page-token repl))
               (functionp lsp) (or (eq system 'mirimacs-common-lisp) (functionp evaluate)))
    (error "Invalid page session for %S in %S" system repl))
  (let* ((page (current-buffer))
         (session
          (with-current-buffer repl
            (setq-local mirimacs--page-token (cl-gensym "mirimacs-page-")
                        mirimacs--page-lsp lsp mirimacs--page-eval evaluate
                        sesman-system system)
            (sesman-register system (list "Page" repl)))))
    (push (cons system session) mirimacs--page-sessions)
    (dolist (hook '(kill-buffer-hook change-major-mode-hook))
      (add-hook hook #'mirimacs--end-page-sessions nil t))
    (with-current-buffer repl
      (let ((end (lambda ()
                   (when (buffer-live-p page)
                     (with-current-buffer page
                       (setq mirimacs--page-sessions (rassq-delete-all session mirimacs--page-sessions))))
                   (mirimacs--unregister-page-session system session))))
        (add-hook 'kill-buffer-hook end nil t)
        (add-hook 'change-major-mode-hook end nil t)))
    session))

(defun mirimacs--page-eval-region (start end)
  (interactive "r")
  (funcall mirimacs--page-eval (buffer-substring-no-properties start end) lexical-binding))

(defun mirimacs--page-eval-last-sexp ()
  (interactive)
  (mirimacs--page-eval-region (save-excursion (backward-sexp) (point)) (point)))

(defun mirimacs--page-eval-defun ()
  (interactive)
  (save-excursion
    (end-of-defun)
    (mirimacs--page-eval-region (save-excursion (beginning-of-defun) (point)) (point))))

(defvar-keymap mirimacs--page-eval-map
  "<remap> <eval-region>" #'mirimacs--page-eval-region
  "<remap> <eval-last-sexp>" #'mirimacs--page-eval-last-sexp
  "<remap> <eval-defun>" #'mirimacs--page-eval-defun)
(add-to-list 'minor-mode-map-alist (cons 'mirimacs--page-eval mirimacs--page-eval-map))
