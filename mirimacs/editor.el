;;; mirimacs display and command-loop integration  -*- lexical-binding: t; -*-

;; The one-window displays use logical order. The standard bindings for
;; left-char and right-char consult these before moving point.
(setq visual-order-cursor-movement nil)
(setq display-buffer-base-action '(display-buffer-same-window))

(defun mirimacs--warning-hook (function)
  ;; On a single text window use warnings.el's echo-area presentation.
  ;; It still logs to *Warnings*. Run user hooks in their usual context.
  (if (eq function #'display-delayed-warnings)
      (let ((noninteractive t)) (funcall function))
    (funcall function)))

(miriel-target-case
 (:node
  ;; A mounted editor may not contain the host's PATH directories.
  ;; Let Node resolve local program names and handle shebangs. Keep
  ;; explicit filenames and remote commands with Eshell's own handlers.
  (defun mirimacs--local-program-p (name _args)
    (not (or (file-name-directory name) (file-remote-p default-directory))))

  (defun mirimacs--run-program (program &rest args)
    (when (bound-and-true-p eshell-in-pipeline-p)
      (error "External pipelines are unavailable"))
    (let ((process-environment (eshell-environment-variables))
          (exec-path (eshell-get-path t))
          status output)
      (run-hook-with-args 'eshell-exec-hook program)
      (with-temp-buffer
        (setq status (apply #'call-process program nil t nil args)
              output (buffer-string)))
      (eshell-output-object output)
      (eshell-set-exit-info (if (numberp status) status -1) (eq status 0))
      (run-hook-with-args 'eshell-kill-hook program status)
      (unless (numberp status) (error "%s: external command failed: %s" program status))
      t)))
 (:browser
  ;; Use Emacs's own color names, including X11 names which CSS either
  ;; doesn't recognize or assigns different RGB values (e.g. Purple).
  (defun mirimacs--rgb (color)
    (when color
      (let ((rgb (cdr (assoc (tty-color-canonicalize color) color-name-rgb-alist))))
        (when rgb (format "#%06x" (tty-color-24bit rgb))))))

  (defun mirimacs--display-colors ()
    (let ((colors (js-object
                   "region" (mirimacs--rgb (face-background 'region))
                   "mode-line" (mirimacs--rgb (face-background 'mode-line-active nil t))
                   "mode-line-inactive" (mirimacs--rgb (face-background 'mode-line-inactive nil t)))))
      (dolist (face (face-list))
        (when (or (string-prefix-p "font-lock-" (symbol-name face))
                  (memq face '(error warning success shadow link)))
          (let ((color (mirimacs--rgb (face-foreground face nil t))))
            (when color (js-set colors (symbol-name face) color)))))
      colors))))

(defun mirimacs--initialize-paths ()
  ;; The build has no user home, program search path or writable mount.
  ;; Recompute dependent Custom defaults in the connected editor. Eshell
  ;; itself creates its private directory when the user starts a shell.
  (let ((noninteractive t))
    (setq abbreviated-home-dir nil)
    (dolist (option '(user-mail-address rmail-spool-directory
                      eshell-directory-name eshell-aliases-file
                      eshell-history-file-name eshell-last-dir-ring-file-name
                      eshell-login-script eshell-rc-script eshell-no-grep-available))
      (when (get option 'standard-value)
        (custom-reevaluate-setting option)))
    (miriel-target-case
     (:node (add-to-list 'eshell-interpreter-alist
                         '(mirimacs--local-program-p . mirimacs--run-program) t))
     (:browser nil))))

(defun mirimacs--save-message ()
  (message (miriel-target-case
            (:node "Wrote %s")
            (:browser "Saved %s for this session. Use Download to keep a copy."))
           (buffer-file-name)))

(defun mirimacs--command (name)
  (let ((cmd (intern name)))
    (unless (commandp cmd) (error "No such command: %s" name))
    (setq this-command cmd)
    ;; A mode whose option was fully declared in this image already has
    ;; its defaults. Keep Customize's normal value and theme tracking, but
    ;; avoid rediscovering C-only variables in cus-start on every toggle.
    (let ((custom-load-recursion
           (or custom-load-recursion
               (and (get cmd 'standard-value)
                    (not (get cmd 'custom-autoload))
                    (not (get cmd 'custom-loads))))))
      (command-execute cmd))))

(defun execute-extended-command (&optional prefixarg)
  (interactive "P")
  (setq prefix-arg prefixarg)
  (mirimacs--prompt "M-x " #'mirimacs--command
                    (lambda (input) (try-completion input obarray #'commandp))))

(defun eval-expression (expression &optional insert-value)
  (interactive "xEval: ")
  (let ((value (eval expression t)))
    (if insert-value (insert (prin1-to-string value))
      (message "%S" value))
    value))

(defun exchange-point-and-mark (&optional _arg)
  (interactive)
  (let ((here (point)))
    (goto-char (mark t))
    (set-mark here)))

(defun mark-whole-buffer ()
  (interactive)
  (goto-char (point-min))
  (set-mark (point-max)))

(defun open-line (n)
  (interactive "*p")
  (save-excursion (newline n)))

(defun kill-word (n)
  (interactive "p")
  (kill-region (point) (progn (forward-word n) (point))))

(defun backward-kill-word (n)
  (interactive "p")
  (kill-word (- n)))

(defun keyboard-quit ()
  (interactive)
  (setq mark-active nil prefix-arg nil)
  (message "Quit"))

(defun isearch-forward ()
  (interactive)
  (mirimacs--search t))

(defun isearch-backward ()
  (interactive)
  (mirimacs--search nil))

(defun save-buffers-kill-terminal ()
  (interactive)
  (mirimacs--quit))

;; Platform translation normally installed by terminal initialization.
(define-key global-map "\t" 'insert-tab)
(define-key global-map [delete] 'delete-char)
(define-key global-map [C-right] 'forward-word)
(define-key global-map [C-left] 'backward-word)
(dolist (table (cdr global-map))
  (when (char-table-p table)
    (set-char-table-range table '(256 . #x10ffff) 'self-insert-command)))

(provide 'mirimacs)
