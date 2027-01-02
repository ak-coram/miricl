;;; Check Eglot with two unsaved files and no source tree.  -*- lexical-binding: t; -*-

(defvar eglot-sync-connect)
(defvar eglot--capf-session)
(defvar eglot-lsp-context)
(defvar eglot-server-programs)
(defvar project-current-directory-override)
(defvar project-find-functions)

;; The display exercise polls this between edits, without issuing any
;; command that could itself start a deferred check.
(defun mirimacs-test-eglot-status ()
  (cond ((or flymake-timer
             (and (memq #'eglot-flymake-backend (flymake-running-backends))
                  (not (memq #'eglot-flymake-backend (flymake-reporting-backends)))))
         "pending")
        ((null (flymake-diagnostics)) "clear")
        ((memq 'eglot-warning (mapcar #'flymake-diagnostic-type (flymake-diagnostics 2)))
         "warning")
        (t "other")))

(defun mirimacs-test-eglot-open (mode)
  ;; Open an existing document during find-file.  The first check must
  ;; reach Flymake without another command or an explicit flymake-start.
  (save-window-excursion
    (switch-to-buffer (current-buffer))
    (let ((name "mirimacs-unknown-function"))
      (insert "(" name ")\n")
      (let ((this-command 'find-file))
        (funcall mode)
        (run-hooks 'post-command-hook))
      (unless (and (eglot-managed-p) flymake-mode
                   (memq #'eglot-flymake-backend (flymake-running-backends)))
        (error "Eglot did not start checking %s" (buffer-name)))
      (unless (flymake-diagnostics 2)
        (accept-process-output (jsonrpc--process (eglot-current-server))
                               jsonrpc-default-request-timeout))
      (let ((diag (car (flymake-diagnostics 2))))
        (unless (and diag (eq (flymake-diagnostic-type diag) 'eglot-warning)
                     (equal name (buffer-substring-no-properties
                                  (flymake-diagnostic-beg diag) (flymake-diagnostic-end diag))))
          (error "Missing initial warning for %s in %s" name (buffer-name))))
      (erase-buffer))))

(let ((eglot-sync-connect t)
      ;; These direct table queries bypass the completion session's
      ;; exit hook.  Don't reuse their candidates in another buffer.
      (eglot--capf-session :none)
      (create-lockfiles nil)
      (first (generate-new-buffer "mirimacs-definition.el"))
      (second (generate-new-buffer "mirimacs-caller.el"))
      (definition (generate-new-buffer "mirimacs-definition.lisp"))
      (caller (generate-new-buffer "mirimacs-caller.lisp"))
      server common-lisp)
  (unwind-protect
      (progn
        (with-current-buffer first
          (setq default-directory "/"
                buffer-file-name (expand-file-name (buffer-name)))
          (mirimacs-test-eglot-open #'emacs-lisp-mode)
          (unless (and (featurep 'eglot) (eglot-managed-p)
                       (setq server (eglot-current-server))
                       (jsonrpc-running-p server))
            (error "Eglot failed to start automatically: %s" (current-message)))
          (unless (and (null (mirimacs--eglot-project default-directory))
                       (let ((eglot-lsp-context t)
                             (project-current-directory-override "/"))
                         (null (mirimacs--eglot-project default-directory)))
                       (let ((eglot-lsp-context t)
                             (eglot-server-programs '((emacs-lisp-mode "user-server"))))
                         (null (mirimacs--eglot-project default-directory))))
            (error "Embedded Elisp server took over unrelated project lookups"))
          (insert "(defun mirimacs-unsaved-λ () 1)\n(mirimacs-unsaved-")
          (let ((table (nth 2 (eglot-completion-at-point))))
            (unless (and table (member "mirimacs-unsaved-λ"
                                       (all-completions "mirimacs-unsaved-" table)))
              (error "Eglot did not see the unsaved definition"))))
        (with-temp-buffer
          (setq default-directory "/" buffer-file-name "/interaction.el")
          (lisp-interaction-mode)
          (run-hooks 'post-command-hook)
          (when (eglot-managed-p)
            (error "Lisp Interaction buffers opted into Eglot"))
          (let ((project-find-functions (list (lambda (_dir) '(transient . "/"))))
                (eglot-lsp-context t))
            (emacs-lisp-mode)
            (unless (equal (project-current) '(transient . "/"))
              (error "Embedded Elisp server ignored an explicit project finder"))))
        (with-current-buffer second
          (setq default-directory "/other/"
                buffer-file-name (expand-file-name (buffer-name)))
          (emacs-lisp-mode)
          (run-hooks 'post-command-hook)
          (unless (and (eglot-managed-p) (eq server (eglot-current-server)))
            (error "Eglot did not share the embedded server across directories"))
          (insert "(mirimacs-unsaved-")
          (let ((table (nth 2 (eglot-completion-at-point))))
            (unless (and table (member "mirimacs-unsaved-λ"
                                       (all-completions "mirimacs-unsaved-" table)))
              (error "Eglot could not complete across buffers"))))
        ;; Both language servers can serve the same virtual project. Keep
        ;; their indexes separate, even when the symbol prefixes coincide.
        (with-current-buffer definition
          (setq default-directory "/" buffer-file-name (expand-file-name (buffer-name)))
          (mirimacs-test-eglot-open #'lisp-mode)
          (unless (and (eglot-managed-p)
                       (setq common-lisp (eglot-current-server))
                       (not (eq server common-lisp)) (jsonrpc-running-p common-lisp)
                       (eq (process-type (jsonrpc--process common-lisp)) 'pipe))
            (error "Expected a distinct Common Lisp Eglot pipe: %s" (current-message)))
          (insert "(defun mirimacs-unsaved-common () 42)\n(mirimacs-unsaved-)")
          (backward-char)
          (let ((table (nth 2 (eglot-completion-at-point))))
            (unless (and table (member "mirimacs-unsaved-common"
                                       (all-completions "mirimacs-unsaved-" table)))
              (error "Common Lisp Eglot missed the unsaved definition"))))
        (with-current-buffer caller
          (setq default-directory "/other/" buffer-file-name (expand-file-name (buffer-name)))
          (lisp-mode)
          (run-hooks 'post-command-hook)
          (unless (and (eglot-managed-p) (eq common-lisp (eglot-current-server)))
            (error "Expected a shared Common Lisp server"))
          (insert "(mirimacs-unsaved-")
          (let* ((table (nth 2 (eglot-completion-at-point)))
                 (names (and table (all-completions "mirimacs-unsaved-" table))))
            (unless (and (member "mirimacs-unsaved-common" names)
                         (not (member "mirimacs-unsaved-λ" names)))
              (error "Unexpected cross-buffer Common Lisp candidates: %S" names))))
        ;; Use a fresh embedded pipe as the page provider.  Its project
        ;; and process output must remain isolated from the editor pipe.
        (dolist (entry (list (list first second server #'mirimacs--elisp-lsp-process)
                             (list definition caller common-lisp #'mirimacs--common-lisp-lsp-process)))
          (let* ((image (nth 2 entry))
                 (token (cl-gensym "mirimacs-page-"))
                 (page nil)
                 (pipe nil)
                 (open (lambda () (setq pipe (funcall (nth 3 entry))))))
            (unwind-protect
                (progn
                  (with-current-buffer (car entry)
                    (let ((eglot-server-programs '((emacs-lisp-mode "user-server")
                                                   (lisp-mode "user-server"))))
                      (mirimacs--eglot-session token open)
                      (unless (and (eglot-managed-p) (eq image (eglot-current-server)))
                        (error "Page link displaced a user Eglot configuration")))
                    (mirimacs--eglot-session token open)
                    (run-hooks 'post-command-hook)
                    (unless (and (eglot-managed-p) (setq page (eglot-current-server))
                                 pipe (eq pipe (jsonrpc--process page))
                                 (not (eq (process-buffer pipe)
                                          (process-buffer (jsonrpc--process image)))))
                      (error "Eglot failed to isolate the page pipe")))
                  (with-current-buffer (cadr entry)
                    (unless (eq image (eglot-current-server))
                      (error "A page link redirected an unlinked file"))
                    (mirimacs--eglot-session token open)
                    (run-hooks 'post-command-hook)
                    (unless (and (eglot-managed-p) (eq page (eglot-current-server)))
                      (error "Eglot did not share the explicitly selected session")))
                  (dolist (file (list (car entry) (cadr entry)))
                    (with-current-buffer file
                      (mirimacs--eglot-session nil nil)
                      (run-hooks 'post-command-hook)
                      (unless (and (eglot-managed-p) (eq image (eglot-current-server)))
                        (error "Unlink did not restore the editor server")))))
              (mirimacs--eglot-close-session token))
            (unless (and (not (jsonrpc-running-p page)) (jsonrpc-running-p image))
              (error "Removing a page did not close just its own server"))))
        ;; Remove the page after sending initialize but before reading
        ;; its reply.  The connection is not in Eglot's project table yet.
        (with-current-buffer first
          (let ((eglot-sync-connect nil)
                (token (cl-gensym "mirimacs-page-"))
                pipe)
            (unwind-protect
                (progn
                  (mirimacs--eglot-session token (lambda () (setq pipe (mirimacs--elisp-lsp-process))))
                  (run-hooks 'post-command-hook)
                  (unless (and pipe (process-live-p pipe) (not (eglot-managed-p)))
                    (error "Expected a pending page initialization")))
              (mirimacs--eglot-session nil nil)
              (mirimacs--eglot-close-session token))
            (unless (and (not (process-live-p pipe)) (eq server (eglot-current-server)))
              (error "Closing a page left a pending language server"))))
        (eglot-shutdown common-lisp)
        (unless (jsonrpc-running-p server) (error "Elisp server stopped with Common Lisp"))
        (eglot-shutdown server)
        (when (jsonrpc-running-p server) (error "Eglot failed to shut down")))
    (when (and server (jsonrpc-running-p server)) (eglot-shutdown server))
    (when (and common-lisp (jsonrpc-running-p common-lisp)) (eglot-shutdown common-lisp))
    (dolist (buffer (list first second definition caller))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))))

'eglot-ok
