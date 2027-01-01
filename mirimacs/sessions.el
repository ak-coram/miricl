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
(defvar-local mirimacs--page-disconnect nil "Release this REPL's connection to its document.")
(defvar-local mirimacs--page-document nil "Identity of the document requesting a runtime.")
(defvar-local mirimacs--page-sessions nil)

(defconst mirimacs--source-systems
  '((emacs-lisp-mode . mirimacs-elisp)
    (lisp-interaction-mode . mirimacs-elisp)
    (lisp-mode . mirimacs-common-lisp)
    (clojure-mode . mirimacs-clojure)))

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
          ((eq system 'mirimacs-common-lisp) (miricl))
          (t (user-error "Run mirimacs-web-clj-repl in a web buffer and link with C-c C-s b")))
    session))

(defun mirimacs--session-quit (system session)
  ;; Upstream sesman-quit unregisters before invoking the provider.
  (if (eq (cadr session) 'image)
      (progn
        (mirimacs--register-image system (car session))
        (message "The editor image runs until Mirimacs exits"))
    (with-current-buffer (cadr session) (mirimacs--end-page-repl))))

(defmacro mirimacs--define-sessions (system &optional name)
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
     ,(when name `(mirimacs--register-image ',system ,name))))

(mirimacs--define-sessions mirimacs-elisp "miriel")
(mirimacs--define-sessions mirimacs-common-lisp "miricl")
(mirimacs--define-sessions mirimacs-clojure)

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
      (let ((session (and sesman-system
                          (eq sesman-system (alist-get major-mode mirimacs--source-systems))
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
             (and lsp (buffer-local-value 'mirimacs--page-token repl)) lsp)))))))

(defun mirimacs--session-leave ()
  (when (and sesman-system (eq sesman-system (alist-get major-mode mirimacs--source-systems)))
    ;; sesman-system is permanent-local.  Do not leave an editor system or
    ;; a dead link behind when changing to a different major mode.
    (let ((links (sesman-current-links sesman-system nil nil '(buffer)))
          (sesman-post-command-hook nil))
      (when links (sesman-unlink links)))
    (kill-local-variable 'sesman-system)))

(defun mirimacs--session-setup ()
  (when-let* ((system (alist-get major-mode mirimacs--source-systems))
              ((null sesman-system)))
    (setq-local sesman-system system)
    ;; Clojure mode is optional.  Keep the package's keymap and any
    ;; existing provider (for example CIDER) intact.
    (when (and (eq major-mode 'clojure-mode) (not (key-binding (kbd "C-c C-s"))))
      (use-local-map (make-composed-keymap (define-keymap "C-c C-s" sesman-map)
                                          (current-local-map))))
    (add-hook 'kill-buffer-hook #'mirimacs--session-leave nil t)
    (add-hook 'change-major-mode-hook #'mirimacs--session-leave nil t)))

(add-hook 'sesman-post-command-hook #'mirimacs--session-sync)
(add-hook 'emacs-lisp-mode-hook #'mirimacs--session-setup)
(add-hook 'lisp-mode-hook #'mirimacs--session-setup)
(add-hook 'clojure-mode-hook #'mirimacs--session-setup t)
(dolist (map (list emacs-lisp-mode-map lisp-interaction-mode-map lisp-mode-map))
  (unless (lookup-key map (kbd "C-c C-s"))
    (define-key map (kbd "C-c C-s") sesman-map)))

(defun mirimacs--page-disconnected (&rest _)
  (user-error "This page REPL is disconnected"))

(defun mirimacs--end-page-repl ()
  (when mirimacs--page-disconnect (funcall mirimacs--page-disconnect)))

(defun mirimacs--unregister-page-session (page system session process)
  ;; Invalidate before deleting the pipe, which calls its sentinel.
  ;; Retain a transcript.  Its C-x C-e must never evaluate in the editor.
  (let ((token mirimacs--page-token))
    (setq mirimacs--page-token nil mirimacs--page-disconnect nil mirimacs--page-lsp nil
          mirimacs--page-eval (and mirimacs--page-eval #'mirimacs--page-disconnected))
    (when (eq sesman-system system) (kill-local-variable 'sesman-system))
    (when (buffer-live-p page)
      (with-current-buffer page
        (setq mirimacs--page-sessions (rassq-delete-all session mirimacs--page-sessions))))
    (when (eq (sesman-session system (car session)) session)
      (sesman-unregister system session))
    (when (process-live-p process) (delete-process process))
    (setq mode-line-process " [disconnected]")
    (unwind-protect (mirimacs--session-sync)
      (mirimacs--eglot-close-session token))))

(defun mirimacs--end-page-sessions ()
  (let ((sessions mirimacs--page-sessions))
    (setq mirimacs--page-document nil mirimacs--page-sessions nil)
    (dolist (entry sessions)
      (when (buffer-live-p (caddr entry))
        (with-demoted-errors "Closing page REPL: %s"
          (with-current-buffer (caddr entry) (mirimacs--end-page-repl)))))))

(defun mirimacs--register-page-session (system repl endpoint process)
  "Link REPL to ENDPOINT on this page until navigation or teardown."
  (let* ((page (current-buffer))
         ;; Sesman uses the name as a regexp when formatting session
         ;; objects.  Page titles may contain arbitrary regexp syntax.
         (name (replace-regexp-in-string "[][\\\\*+?^$]" "" (buffer-name page)))
         (live (lambda () (or endpoint (mirimacs--page-disconnected))))
         (session
          (with-current-buffer repl
            (setq-local mirimacs--page-token (cl-gensym "mirimacs-page-")
                        mirimacs--page-lsp (lambda () (mirimacs--page-process (funcall live) t))
                        mirimacs--page-eval
                        (unless (eq system 'mirimacs-common-lisp)
                          (lambda (text lexical)
                            (message "%s" (js-await (js-invoke (funcall live) "evaluate"
                                                               text lexical)))))
                        sesman-system system)
            (sesman-register system (list name repl)))))
    (push (cons system session) mirimacs--page-sessions)
    (dolist (hook '(kill-buffer-hook change-major-mode-hook))
      (add-hook hook #'mirimacs--end-page-sessions nil t))
    (with-current-buffer repl
      (setq mirimacs--page-disconnect
            (lambda ()
              ;; Also revoke any evaluation or reconnect closures that
              ;; were saved by a source buffer or by Eglot.
              (setq endpoint nil)
              (mirimacs--unregister-page-session page system session process)))
      (add-hook 'kill-buffer-hook #'mirimacs--end-page-repl nil t)
      (add-hook 'change-major-mode-hook #'mirimacs--end-page-repl nil t)
      (set-process-sentinel
       process (lambda (pipe _event)
                 (when (and (not (process-live-p pipe)) (buffer-live-p repl))
                   (with-current-buffer repl (mirimacs--end-page-repl))))))
    session))

(defun mirimacs--start-page-repl (system language endpoint)
  (let ((repl (generate-new-buffer (format "*%s %s*" language (buffer-name))))
        (document mirimacs--page-document)
        process session)
    (unwind-protect
        (progn
          (with-current-buffer repl
            (if (eq system 'mirimacs-common-lisp)
                (progn
                  (require 'inf-lisp)
                  (inferior-lisp-mode)
                  (setq-local inferior-lisp-buffer repl))
              (require 'comint)
              (comint-mode)
              (set-syntax-table (if (eq system 'mirimacs-elisp)
                                    emacs-lisp-mode-syntax-table
                                  lisp-data-mode-syntax-table))
              (setq-local lexical-binding t))
            (setq-local comint-ptyp nil
                        comint-prompt-regexp (if (eq system 'mirimacs-clojure)
                                                 "^\\(?:[^ \t\n]+=>\\|\\.\\.\\.\\) "
                                               (concat "^" language "> ")))
            (setq process (mirimacs--page-process endpoint nil))
            (set-process-buffer process repl)
            (set-process-filter process #'comint-output-filter)
            (run-hooks 'comint-exec-hook))
          (unless (and (eq document mirimacs--page-document) (process-live-p process))
            (mirimacs--page-disconnected))
          (setq session (mirimacs--register-page-session system repl endpoint process))
          repl)
      (unless session
        (when (and process (process-live-p process)) (delete-process process))
        (when (buffer-live-p repl) (kill-buffer repl))))))

(defun mirimacs-web--repl (system language)
  (unless (and (derived-mode-p 'mirimacs-web-mode) mirimacs-web--view
               (eq mirimacs-web-load-state 'ready))
    (user-error "Open a live desktop web page and wait for it to load"))
  (let ((repl (cadr (alist-get system mirimacs--page-sessions))))
    (unless repl
      (unless mirimacs--page-document (setq mirimacs--page-document (make-symbol "document")))
      (let* ((document mirimacs--page-document)
             (endpoint (js-await (js-invoke mirimacs-web--view "runtime" language))))
        ;; A reload can replace the document without changing URL or view.
        (unless (eq document mirimacs--page-document) (mirimacs--page-disconnected))
        (setq repl (or (cadr (alist-get system mirimacs--page-sessions))
                       (mirimacs--start-page-repl system language endpoint)))))
    (pop-to-buffer repl '(nil (category . comint)))))

(defun mirimacs-web-el-repl ()
  "Open an Emacs Lisp REPL in the current live web page.
Use C-c C-s b in an Emacs Lisp buffer to link it to this page."
  (interactive)
  (mirimacs-web--repl 'mirimacs-elisp "elisp"))

(defun mirimacs-web-cl-repl ()
  "Open an inferior Common Lisp REPL in the current live web page.
Use C-c C-s b in a Common Lisp buffer to link it to this page."
  (interactive)
  (mirimacs-web--repl 'mirimacs-common-lisp "common-lisp"))

(defun mirimacs-web-clj-repl ()
  "Open a Clojure REPL in the current live web page.
Use C-c C-s b in a Clojure mode buffer to link it to this page."
  (interactive)
  (mirimacs-web--repl 'mirimacs-clojure "clojure"))

(defun mirimacs--page-eval-region (start end)
  (interactive "r")
  (funcall mirimacs--page-eval (buffer-substring-no-properties start end) lexical-binding))

(defun mirimacs--page-eval-region-or-buffer ()
  (interactive)
  (if (use-region-p)
      (mirimacs--page-eval-region (region-beginning) (region-end))
    (mirimacs--page-eval-region (point-min) (point-max))))

(defun mirimacs--page-eval-last-sexp ()
  (interactive)
  (mirimacs--page-eval-region (save-excursion (backward-sexp) (point)) (point)))

(defun mirimacs--page-eval-print-last-sexp ()
  (interactive)
  (insert "\n" (mirimacs--page-eval-last-sexp) "\n"))

(defun mirimacs--page-eval-defun ()
  (interactive)
  (save-excursion
    (end-of-defun)
    (mirimacs--page-eval-region (save-excursion (beginning-of-defun) (point)) (point))))

(defvar-keymap mirimacs--page-eval-map
  "<remap> <eval-region>" #'mirimacs--page-eval-region
  "<remap> <elisp-eval-region-or-buffer>" #'mirimacs--page-eval-region-or-buffer
  "<remap> <eval-last-sexp>" #'mirimacs--page-eval-last-sexp
  "<remap> <eval-print-last-sexp>" #'mirimacs--page-eval-print-last-sexp
  "<remap> <eval-defun>" #'mirimacs--page-eval-defun)
(add-to-list 'minor-mode-map-alist (cons 'mirimacs--page-eval mirimacs--page-eval-map))
