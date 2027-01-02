;;; Use the editor's embedded language servers.  -*- lexical-binding: t; -*-

(defconst mirimacs--eglot-contacts
  '(((emacs-lisp-mode :language-id "elisp") . mirimacs--eglot-elisp)
    ((lisp-mode :language-id "common-lisp") . mirimacs--eglot-common-lisp)))

(defvar eglot-lsp-context)
(defvar eglot--cached-server)
(defvar eglot--servers-by-project)
(defvar eglot-server-programs)
(defvar-local mirimacs--eglot-page nil
  "Explicitly linked page's (SESSION-TOKEN . LSP-PROCESS-FACTORY).")

(defun mirimacs--eglot-page-project (token)
  (cons 'mirimacs--eglot-page token))

(defun mirimacs--eglot-contact (project default)
  ;; Eglot retains this factory for reconnects from unrelated buffers.
  (list 'eglot-lsp-server :process
        (if (and mirimacs--eglot-page
                 (equal project (mirimacs--eglot-page-project (car mirimacs--eglot-page))))
            (cdr mirimacs--eglot-page)
          default)))

(defun mirimacs--eglot-elisp (_interactive project)
  (mirimacs--eglot-contact project #'mirimacs--elisp-lsp-process))

(defun mirimacs--eglot-common-lisp (_interactive project)
  (mirimacs--eglot-contact project #'mirimacs--common-lisp-lsp-process))

(defun mirimacs--eglot-clojure (_interactive project)
  (unless (and mirimacs--eglot-page
               (equal project (mirimacs--eglot-page-project (car mirimacs--eglot-page))))
    (user-error "The Clojure page is disconnected"))
  (mirimacs--eglot-contact project nil))

(defun mirimacs--eglot-track-page (server)
  ;; Eglot indexes a server only after the initialize reply.  The page
  ;; can disappear while that request is still in flight.
  (let ((project (eglot--project server)))
    (when (eq (car-safe project) 'mirimacs--eglot-page)
      (put (cdr project) 'mirimacs--eglot-server server))))

(with-eval-after-load 'eglot
  ;; Eglot indexes servers by project and jsonrpc names process buffers
  ;; after the project.  Sharing a name would share process output too.
  (cl-defmethod project-root ((_project (head mirimacs--eglot-page)))
    "/.mirimacs/")
  (cl-defmethod project-name ((project (head mirimacs--eglot-page)))
    (symbol-name (cdr project)))
  (add-hook 'eglot-server-initialized-hook #'mirimacs--eglot-track-page)
  ;; Existing user associations take precedence.
  (dolist (contact mirimacs--eglot-contacts)
    (add-to-list 'eglot-server-programs contact t)))

(defun mirimacs--eglot-project (_directory)
  ;; Each embedded server indexes open buffers and live definitions across
  ;; the editor. Use the existing virtual directory as its shared identity
  ;; so a file at / cannot accidentally match a different transient project.
  (when (and eglot-lsp-context (not project-current-directory-override)
             (memq (cdr (eglot--lookup-mode major-mode))
                   '(mirimacs--eglot-elisp mirimacs--eglot-common-lisp mirimacs--eglot-clojure)))
    (if mirimacs--eglot-page
        (mirimacs--eglot-page-project (car mirimacs--eglot-page))
      '(transient . "/.mirimacs/"))))

(defun mirimacs--eglot-session (token process-fn)
  "Route this file to TOKEN's LSP process factory PROCESS-FN.
Use nil for both arguments to return to the editor image."
  ;; A user-installed Clojure mode has no editor-image server. Only
  ;; replace GNU's default external contact in an explicitly linked file.
  (when (and token buffer-file-name (eq major-mode 'clojure-mode))
    (require 'eglot)
    (when (and (not (eglot-managed-p))
               (equal (cdr (eglot--lookup-mode major-mode)) '("clojure-lsp"))
               (equal project-find-functions '(project-try-vc))
               (not project-current-directory-override))
      (setq-local eglot-server-programs
                  (cons '(clojure-mode . mirimacs--eglot-clojure) eglot-server-programs))
      (add-hook 'project-find-functions #'mirimacs--eglot-project nil t)))
  (when (and (featurep 'eglot) buffer-file-name
             (memq major-mode '(emacs-lisp-mode lisp-mode clojure-mode))
             (not (eq token (car mirimacs--eglot-page))))
    (let* ((server (and (eglot-managed-p) (eglot-current-server)))
           ;; A manually started server can override the default contact.
           (factory (and server (plist-get (eglot--saved-initargs server) :process)))
           (ours (or (not server)
                     (memq factory '(mirimacs--elisp-lsp-process
                                     mirimacs--common-lisp-lsp-process))
                     (and mirimacs--eglot-page (eq factory (cdr mirimacs--eglot-page)))))
           (route (and ours
                       (let* ((eglot-lsp-context t)
                              (project (mirimacs--eglot-project default-directory)))
                         (and project (equal project (project-current)))))))
      (when (or route mirimacs--eglot-page
                (eq (cdar eglot-server-programs) 'mirimacs--eglot-clojure))
        ;; Close only this document.  Other files may use the same server.
        (when (and server ours)
          (eglot--signal-textDocument/didClose)
          (eglot--managed-mode-off))
        (setq mirimacs--eglot-page (and route token (cons token process-fn)))
        (when (and (eq major-mode 'clojure-mode) (not mirimacs--eglot-page)
                   (eq (cdar eglot-server-programs) 'mirimacs--eglot-clojure))
          (pop eglot-server-programs)
          (when (eq eglot-server-programs (default-value 'eglot-server-programs))
            (kill-local-variable 'eglot-server-programs))
          (remove-hook 'project-find-functions #'mirimacs--eglot-project t))
        (when (and route (or token (not (eq major-mode 'clojure-mode))))
          (setq eglot--cached-server nil)
          (eglot--maybe-activate-editing-mode)
          (unless (eglot-managed-p) (eglot-ensure)))))))

(defun mirimacs--eglot-close-session (token)
  "Release TOKEN's servers even if all its source buffers have gone."
  (when (featurep 'eglot)
    (let* ((project (mirimacs--eglot-page-project token))
           (ready (gethash project eglot--servers-by-project))
           (latest (get token 'mirimacs--eglot-server)))
      (put token 'mirimacs--eglot-server nil)
      (when (and latest (not (memq latest ready)) (jsonrpc-running-p latest))
        ;; An uninitialized server cannot accept shutdown.  Cancel the
        ;; request and its timer before the process sentinel runs.
        (dolist (request (jsonrpc--continuations latest))
          (jsonrpc--remove latest (car request)))
        (delete-process (jsonrpc--process latest))
        (jsonrpc-shutdown latest t)
        (kill-buffer (jsonrpc-events-buffer latest)))
      (dolist (server ready)
        (when (jsonrpc-running-p server)
          (with-demoted-errors "Closing page language server: %s"
            (eglot-shutdown server))))
      (remhash project eglot--servers-by-project))))

(defun mirimacs--eglot-ensure ()
  "Connect interactive Emacs Lisp and Common Lisp files to Eglot."
  (when (and after-init-time buffer-file-name (not noninteractive)
             (memq major-mode '(emacs-lisp-mode lisp-mode)))
    (require 'eglot)
    ;; Preserve explicit project backends and workspace preferences.
    (when (equal project-find-functions '(project-try-vc))
      (add-hook 'project-find-functions #'mirimacs--eglot-project nil t))
    ;; eglot-ensure appends a local connector after the global hooks (t).
    ;; The embedded handshake can finish synchronously and Flymake then
    ;; appends its first check to the global post-command hook.  Run just
    ;; the new connector before t so that check runs on the opening command.
    (let ((before post-command-hook))
      (eglot-ensure)
      (when (and (local-variable-p 'post-command-hook)
                 (listp before) (listp post-command-hook)
                 (not mirimacs--eglot-page)
                 (rassq (cdr (eglot--lookup-mode major-mode)) mirimacs--eglot-contacts))
        (let ((added (cl-set-difference (cdr (memq t post-command-hook)) before)))
          (when (and added (null (cdr added)))
            (remove-hook 'post-command-hook (car added) t)
            (add-hook 'post-command-hook (car added) nil t)))))))

(add-hook 'emacs-lisp-mode-hook #'mirimacs--eglot-ensure)
(add-hook 'lisp-mode-hook #'mirimacs--eglot-ensure)
