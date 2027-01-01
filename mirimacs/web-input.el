;;; Keyboard routing for live web buffers.  -*- lexical-binding: t; -*-

(defvar mirimacs-web-direct-input-mode)

(defconst mirimacs-web--native-keys
  '((?\t indent-for-tab-command) (?\r newline newline-and-indent)
    (?\C-? delete-backward-char backward-delete-char-untabify)
    (delete delete-char delete-forward-char)
    (left left-char backward-char) (right right-char forward-char)
    (up previous-line) (down next-line)
    (home move-beginning-of-line) (end move-end-of-line)
    (prior scroll-down-command) (next scroll-up-command))
  "Ordinary editing keys handled by the focused HTML control.
Rebinding one to a different command gives it back to Emacs.")

(defun mirimacs-web--input-keys ()
  "Return the first strokes that should enter the Emacs command loop."
  ;; A webview must make the initial decision synchronously in Chromium.
  ;; Resolve shadowing and remaps here.  Leave the rest of each sequence
  ;; to the same reader as in other Emacs buffers.
  (let ((events (make-hash-table :test #'eq)) keys)
    (dolist (map (current-active-maps t))
      (map-keymap
       (lambda (key binding)
         (when (and binding (or (integerp key) (symbolp key)))
           (puthash key t events)))
       map)
      ;; Meta characters appear under the ESC prefix in a keymap.
      (let ((meta (lookup-key map (vector meta-prefix-char))))
        (when (keymapp meta)
          (map-keymap
           (lambda (key binding)
             (when (and binding (integerp key))
               (puthash (event-convert-list (list 'meta key)) t events)))
           meta))))
    (maphash
     (lambda (key _)
       (let* ((command (key-binding (vector key) t))
              (native (cdr (assq key mirimacs-web--native-keys))))
         (unless (or (memq command '(nil undefined self-insert-command))
                     (and native
                          (memq (if (eq command 'mirimacs-web--motion)
                                    (key-binding (vector key) t t)
                                  command)
                                native)))
           (push (single-key-description key) keys))))
     events)
    keys))

(defun mirimacs-web--input-refresh ()
  (when (and mirimacs-web--view (not isearch-mode))
    (js-invoke mirimacs-web--view "inputBindings"
               (if mirimacs-web-direct-input-mode
                   (js-array "C-g")
                 (apply #'js-array (mirimacs-web--input-keys)))
               (and (not mirimacs-web-direct-input-mode)
                    (eq (key-binding "\C-q") 'quoted-insert)))))

(defun mirimacs-web--input-setup ()
  (mirimacs-web--input-refresh)
  (add-hook 'post-command-hook #'mirimacs-web--input-refresh nil t))

(defun mirimacs-web--leave-direct-input ()
  "Return keyboard control to Emacs in this web buffer."
  (interactive)
  (mirimacs-web-direct-input-mode -1))

(define-minor-mode mirimacs-web-direct-input-mode
  "Send keys directly to this web page until C-g.
With the mode disabled, Emacs bindings take precedence.  Type C-q
to send just the next keystroke directly to the page."
  :lighter " Direct"
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map "\C-g" #'mirimacs-web--leave-direct-input)
            map)
  (when (and mirimacs-web-direct-input-mode (not (memq 'live mirimacs-web-capabilities)))
    (setq mirimacs-web-direct-input-mode nil)
    (user-error "Direct input requires a live web buffer"))
  (mirimacs-web--input-refresh))

(defconst mirimacs-web--motions
  '((forward-char "character" 1) (backward-char "character" -1)
    (next-line "line" 1) (previous-line "line" -1)
    (move-beginning-of-line "lineboundary" -1) (move-end-of-line "lineboundary" 1)
    (beginning-of-buffer "documentboundary" -1) (end-of-buffer "documentboundary" 1)
    (scroll-up-command "page" 1) (scroll-down-command "page" -1)
    (delete-char "delete" 1) (delete-forward-char "delete" 1)))

(defun mirimacs-web--motion (arg)
  "Apply the Emacs command to the page or its active text field."
  (interactive "P")
  (unless mirimacs-web--view (user-error "No live page here"))
  (let* ((entry (assq this-original-command mirimacs-web--motions))
         (unit (cadr entry)))
    (unless entry (user-error "Use a motion command in a web buffer"))
    (js-invoke mirimacs-web--view "motion" (if (and arg (equal unit "page")) "scroll" unit)
               (* (nth 2 entry) (prefix-numeric-value arg)))))

(dolist (entry mirimacs-web--motions)
  (define-key mirimacs-web-live-map (vector 'remap (car entry)) #'mirimacs-web--motion))
