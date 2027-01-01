;;; Exercise actual page commands with the NW.js fixture.  -*- lexical-binding: t; -*-

(defvar mirimacs-test-page-directory (file-name-directory load-file-name))
(defvar mirimacs-test-page-repls nil)
(defvar eglot-sync-connect)

(defun mirimacs-test-page-eglot (repl mode)
  (let ((eglot-sync-connect t)
        (system (buffer-local-value 'sesman-system repl)))
    (with-temp-buffer
      (setq buffer-file-name (expand-file-name (symbol-name mode)))
      (if (eq mode 'clojure-mode)
          ;; Exercise the optional mode's hook without installing a package.
          (progn (setq major-mode mode) (run-hooks 'clojure-mode-hook))
        (funcall mode))
      (sesman-link-with-buffer nil (sesman-session-for-object system repl))
      (run-hooks 'post-command-hook)
      (unless (and (eglot-managed-p)
                   (eq (cdr (eglot--project (eglot-current-server)))
                       (buffer-local-value 'mirimacs--page-token repl)))
        (error "Page Eglot connection failed for %s" mode)))))

(defun mirimacs-test-page-runtimes ()
  (interactive)
  (dolist (entry '((mirimacs-web-clj-repl "page.clj" clojure-mode)
                   (mirimacs-web-cl-repl "page.lisp" lisp-mode)
                   (mirimacs-web-el-repl "page-elisp.el" emacs-lisp-mode)))
    (let ((text (with-temp-buffer
                  (insert-file-contents (expand-file-name (cadr entry) mirimacs-test-page-directory))
                  (buffer-substring-no-properties
                   (point-min) (or (and (search-forward ";; client" nil t)
                                        (line-beginning-position))
                                   (point-max))))))
      (save-window-excursion
        (call-interactively (car entry))
        (let ((process (get-buffer-process (current-buffer))))
          (unless (process-live-p process) (error "Missing page REPL for %S" (car entry)))
          (process-send-string process text)
          (push (cons (current-buffer) (nth 2 entry)) mirimacs-test-page-repls)
          (mirimacs-test-page-eglot (current-buffer) (nth 2 entry))))))
  (message "Page ports %d %d %d"
           (mirimacs-web-start-server "nrepl")
           (mirimacs-web-start-server "swank")
           (mirimacs-web-start-server "slynk")))

(defun mirimacs-test-page-disconnected ()
  (interactive)
  (pcase-dolist (`(,repl . ,mode) mirimacs-test-page-repls)
    (with-current-buffer repl
      (when (or mirimacs--page-token (process-live-p (get-buffer-process repl)))
        (error "Active REPL after page reload in %s" repl))
      (when (eq mode 'clojure-mode)
        (let ((text (buffer-substring-no-properties (point-min) (point-max))))
          (unless (and (string-prefix-p "user=> " text)
                       (string-match-p "\nuser=> " text)
                       (not (string-match-p "clojure> " text)))
            (error "Unexpected Clojure page prompts in %S" text)))))
    (kill-buffer repl))
  (setq mirimacs-test-page-repls nil)
  (message "Page REPLs disconnected"))
