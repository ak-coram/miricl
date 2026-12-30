;;; mirimacs display and command-loop integration  -*- lexical-binding: t; -*-

;; Both displays use logical order. The standard bindings for
;; left-char and right-char consult these before moving point.
(setq visual-order-cursor-movement nil)
(setq display-buffer-base-action '(display-buffer-same-window))

(defun mirimacs--palette-face-p (face)
  (or (string-prefix-p "font-lock-" (symbol-name face))
      (memq face '(error warning success shadow link))))

(defun mirimacs--warning-hook (function)
  ;; Use warnings.el's echo-area presentation.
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
        (when (mirimacs--palette-face-p face)
          (let ((color (mirimacs--rgb (face-foreground face nil t))))
            (when color (js-set colors (symbol-name face) color)))))
      colors))))

(defun mirimacs--display-foreground (face)
  ;; Modes loaded after startup can add faces. Ask faces.el to resolve
  ;; their inherited foreground against the current frame.
  (save-match-data
    (cond ((mirimacs--palette-face-p face) (symbol-name face))
          ((facep face)
           (let ((color (face-foreground face nil t)))
             (when color
               (miriel-target-case
                (:node (tty-color-translate color))
                (:browser (mirimacs--rgb color)))))))))

(defun mirimacs--fontify (start end)
  ;; The hosts redisplay after input. Finish pending syntax invalidation
  ;; here so changes in string or comment delimiters reach following lines.
  (save-match-data
    (when (and (bound-and-true-p jit-lock-context-unfontify-pos)
               (< jit-lock-context-unfontify-pos (point-max)))
      (jit-lock-context-fontify))
    (font-lock-ensure start end)))

(defun mirimacs--initialize-paths ()
  ;; The build has no user home, program search path or writable mount.
  ;; Recompute dependent Custom defaults in the connected editor. Eshell
  ;; itself creates its private directory when the user starts a shell.
  (let ((noninteractive t))
    (setq abbreviated-home-dir nil)
    ;; minibuffer.el sees system-type 'mirimacs while building the image.
    ;; Learn the mounted filesystem's default before loading user settings.
    (setq read-file-name-completion-ignore-case
          (file-name-case-insensitive-p default-directory))
    (dolist (option '(user-mail-address rmail-spool-directory
                      eshell-directory-name eshell-aliases-file
                      eshell-history-file-name eshell-last-dir-ring-file-name
                      eshell-login-script eshell-rc-script eshell-no-grep-available))
      (when (get option 'standard-value)
        (custom-reevaluate-setting option)))
    (miriel-target-case
     (:node
      ;; The host's temp directory can be on another volume or outside
      ;; the mount.  Keep /tmp/ unless a host setting resolves here.
      (catch 'found
        (dolist (dir (list (getenv "TMPDIR") (getenv "TMP") (getenv "TEMP")))
          (when (and dir (file-name-absolute-p dir)
                     (condition-case nil (file-accessible-directory-p dir) (file-error nil)))
            (setq temporary-file-directory (file-name-as-directory (expand-file-name dir)))
            (throw 'found t))))
      (add-to-list 'eshell-interpreter-alist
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

;; A prompt is resumed by the display on each keystroke.  Complete its
;; text up to point without entering a recursive minibuffer read.
(defvar mirimacs--completion-window nil)
(defvar completion-show-help)
(defvar completions-highlight-face)

(defun mirimacs--hide-completions ()
  (let ((window mirimacs--completion-window))
    (setq mirimacs--completion-window nil)
    (when (and (window-live-p window) (window-parent window)
               (eq (window-buffer window) (get-buffer "*Completions*")))
      (delete-window window))))

(defun mirimacs--show-completions (matches prefix)
  ;; Use the standard list mode and layout. Its usual navigation help
  ;; assumes a recursive minibuffer with its own keymap.
  (let ((standard-output (get-buffer-create "*Completions*"))
        (inhibit-read-only t)
        (completion-show-help nil)
        (completions-highlight-face nil))
    (unless (get-buffer-window standard-output)
      (setq mirimacs--completion-window
            (condition-case nil (split-window-below) (error nil)))
      (when mirimacs--completion-window
        (set-window-buffer mirimacs--completion-window standard-output)))
    (when (get-buffer-window standard-output)
      (with-current-buffer standard-output
        (setq buffer-undo-list t)
        (erase-buffer))
      (display-completion-list (sort matches #'string-lessp) prefix)
      (with-current-buffer standard-output
        (goto-char (point-min))
        (set-buffer-modified-p nil)
        (setq buffer-read-only t)))))

(defun mirimacs--try-completion (input table &optional predicate)
  (let ((result (try-completion input table predicate)))
    (when (and completion-auto-help (equal result input) (> (minibuffer-depth) 0))
      (let ((matches (all-completions input table predicate)))
        (when (cdr matches)
          (mirimacs--show-completions matches
                                      (if (eq table #'completion-file-name-table)
                                          (file-name-nondirectory input)
                                        input)))))
    result))

(defun mirimacs--complete-file (input)
  ;; Only the connected user's home is available for tilde expansion.
  (if (and (string-prefix-p "~" input) (not (file-name-directory input)))
      (and (equal input "~") "~/")
    (let ((completion-ignore-case read-file-name-completion-ignore-case))
      (mirimacs--try-completion input #'completion-file-name-table))))

(defvar read-buffer-completion-ignore-case nil)

(defun mirimacs--complete-buffer (input)
  (let ((completion-ignore-case read-buffer-completion-ignore-case))
    (mirimacs--try-completion input (mapcar #'buffer-name (buffer-list))
                              (when (equal input "")
                                (lambda (name) (not (string-prefix-p " " name)))))))

(defun mirimacs--complete-expression (input)
  (with-syntax-table emacs-lisp-mode-syntax-table
    (let ((start (length input)))
      (while (and (> start 0)
                  (memq (char-syntax (aref input (1- start))) '(?w ?_)))
        (setq start (1- start)))
      (when (< start (length input))
        (let ((match (mirimacs--try-completion
                      (substring input start) obarray
                      (when (and (> start 0) (eq (aref input (1- start)) ?\())
                        #'fboundp))))
          (when (stringp match) (concat (substring input 0 start) match)))))))

(defun execute-extended-command (&optional prefixarg)
  (interactive "P")
  (setq prefix-arg prefixarg)
  (mirimacs--prompt "M-x " #'mirimacs--command
                    (lambda (input) (mirimacs--try-completion input obarray #'commandp))))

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

(defun mirimacs--merge-messages ()
  ;; Compare the last two complete lines, as in xdisp.c.  Compare the
  ;; text literally, even if the message contains regexp metacharacters.
  (forward-line -1)
  (unless (bobp)
    (let* ((start (point))
           (line (buffer-substring-no-properties start (1- (point-max))))
           (prev (progn (forward-line -1)
                        (buffer-substring-no-properties (point) (1- start))))
           (suffix (and (string-prefix-p line prev) (substring prev (length line))))
           (count
            (cond ((equal line prev) 2)
                  ((and suffix (string-match "\\` \\[\\([1-9][0-9]*\\) times\\]\\'" suffix))
                   (1+ (string-to-number (match-string 1 suffix))))
                  ((and (string-match "\\.\\.\\." line)
                        (string-prefix-p (substring line 0 (match-end 0)) prev)) 1))))
      (when count
        (delete-region (point) start)
        (when (> count 1)
          (goto-char (1- (point-max)))
          (insert (format " [%d times]" count)))))))

(defun mirimacs--log-message (text)
  (unless (stringp messages-buffer-name)
    (setq messages-buffer-name "*Messages*"))
  (let ((limit message-log-max)
        (message-log-max nil)
        (deactivate-mark nil)
        (inhibit-modification-hooks t)
        (inhibit-read-only t))
    (save-match-data
      (with-current-buffer (or (get-buffer messages-buffer-name)
                               (with-current-buffer (get-buffer-create messages-buffer-name)
                                 (messages-buffer-mode)
                                 (current-buffer)))
        (buffer-disable-undo)
        (save-restriction
          (widen)
          (let ((follow (eobp)))
            (save-excursion
              (goto-char (point-max))
              (insert (substring-no-properties text) "\n")
              (mirimacs--merge-messages)
              (when (natnump limit)
                (goto-char (point-max))
                (forward-line (- limit))
                (delete-region (point-min) (point))))
            (when follow (goto-char (point-max)))))))))

(provide 'mirimacs)
