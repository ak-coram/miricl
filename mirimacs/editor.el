;;; mirimacs display and command-loop integration  -*- lexical-binding: t; -*-

;; Both displays use logical order. The standard bindings for
;; left-char and right-char consult these before moving point.
(setq visual-order-cursor-movement nil)

;; Help can appear in the middle of a command. Let GNU's fallback
;; actions reuse or split a window so the command keeps its keymap.
(defun mirimacs--display-buffer (buffer alist)
  (unless (buffer-match-p '(derived-mode . help-mode) buffer)
    (display-buffer-same-window buffer alist)))

(setq display-buffer-base-action '(mirimacs--display-buffer))

(defun mirimacs--compiled-closure (compiler form)
  ;; A function object is already executable, including when a library
  ;; asks to compile its own definitions by name. As in byte-compile,
  ;; inspect only the direct function cell. A bare lambda such as a
  ;; generated CC Mode matcher belongs to the caller's Lisp dialect.
  (let* ((fn (if (symbolp form) (symbol-function form) form))
         (closure (interpreted-function-p fn)))
    (if (or closure (eq (car-safe form) 'lambda))
        (bytecomp--displaying-warnings
         (lambda ()
           ;; EVAL can defer a bad signature until invocation.  Both
           ;; compilation paths must check it before returning a function.
           (let ((args (if closure (aref fn 0) (cadr form))))
             (unless (proper-list-p args)
               (signal 'wrong-type-argument (list 'proper-list-p args)))
             (byte-compile-check-lambda-list args))
           (if closure fn
             ;; Run GNU's capture checks on the same expansion we lower.
             ;; Its converted form uses bytecode-only closure operations.
             (defvar byte-compile-lexical-variables)
             (let ((byte-compile-lexical-variables nil)
                   (expanded (macroexpand-all form)))
               (cconv-closure-convert expanded)
               (eval expanded lexical-binding)))))
      (if (native-comp-function-p fn) fn (funcall compiler form)))))

;; bytecomp may compile its own definitions between providing the feature
;; and returning from load. Install the advice when the feature is provided.
(let ((install (lambda ()
                 (advice-add 'byte-compile :around #'mirimacs--compiled-closure))))
  (push install (alist-get 'bytecomp after-load-alist))
  (when (featurep 'bytecomp) (funcall install)))

(defun mirimacs--native-compile (compiler form &optional output)
  ;; Only GNU's compiler can write .eln files or expose its pass results.
  (if (or output (stringp form) (bound-and-true-p comp-post-pass-hooks))
      (funcall compiler form output)
    (let* ((byte-compile-debug t)
           (named (symbolp form))
           (fn (if named (symbol-function form) form))
           (compiled
            (cond
             ;; A raw lambda stored in a function cell uses dynamic scope.
             ;; An expression supplied directly uses the caller's dialect.
             ((eq (car-safe fn) 'lambda)
              (unless (and (consp (cdr fn)) (proper-list-p fn))
                (signal 'invalid-function (list fn)))
              (let ((lexical-binding (and (not named) lexical-binding)))
                (byte-compile fn)))
             ;; Check source signatures without losing captured cells.
             ((interpreted-function-p fn) (byte-compile fn))
             (t fn))))
      (unless (native-comp-function-p compiled)
        (signal 'invalid-function (list form)))
      (when (and named (not (eq fn compiled)))
        (fset form compiled))
      compiled)))

(with-eval-after-load 'comp
  (advice-add 'native-compile :around #'mirimacs--native-compile))

(defvar quail-current-translations)
(defvar quail-guidance-translations-starting-column)

(defun mirimacs--quail-fit-page (update &rest args)
  ;; Quail retries a candidate on the next page when its width plus
  ;; three label columns reaches the available width. If a candidate
  ;; cannot fit even on an empty page, that retry makes no progress.
  ;; Give the calculation room for one candidate. Display still uses
  ;; the actual window width and the user's guidance position.
  (let ((candidates (cdr quail-current-translations))
        (limit (- (window-width) 4))
        (quail-guidance-translations-starting-column quail-guidance-translations-starting-column))
    (dotimes (index (length candidates))
      (let* ((item (aref candidates index))
             (width (if (integerp item) (char-width item) (string-width item))))
        (setq quail-guidance-translations-starting-column
              (min quail-guidance-translations-starting-column (- limit width)))))
    (apply update args)))

(with-eval-after-load 'quail
  (advice-add 'quail-update-current-translations :around #'mirimacs--quail-fit-page))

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
  ;; Let Node resolve foreground program names and handle shebangs.
  ;; Leave subjobs to Eshell so it can record and signal the process.
  (defun mirimacs--local-program-p (name _args)
    (not (or (file-name-directory name) (file-remote-p default-directory)
             (bound-and-true-p eshell-current-subjob-p))))

  (defvar eshell-supports-asynchronous-processes)
  (defun mirimacs--eshell-command (run command args)
    (if (and (bound-and-true-p eshell-current-subjob-p)
             (not (file-remote-p default-directory))
             (not (file-remote-p command)))
        (let ((eshell-supports-asynchronous-processes t))
          (funcall run command args))
      (funcall run command args)))

  (with-eval-after-load 'esh-ext
    (advice-add 'eshell-connection-local-command :around #'mirimacs--eshell-command))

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
  ;; The browser supplies already decoded text only for the current
  ;; middle click.  Install the methods when select has loaded.
  (defvar mirimacs--primary-selection nil)
  (with-eval-after-load 'select
    (eval '(cl-defmethod gui-backend-get-selection
               ((_selection (eql 'PRIMARY)) (_type (eql 'STRING)))
             mirimacs--primary-selection)
          t))

  ;; Use Emacs's own color names, including X11 names which CSS either
  ;; doesn't recognize or assigns different RGB values (e.g. Purple).
  (defun mirimacs--rgb (color)
    (when color
      (let ((rgb (tty-color-standard-values (tty-color-canonicalize color))))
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

(defun mirimacs--color (color)
  (when (stringp color)
    (miriel-target-case
     (:node (tty-color-translate color))
     (:browser (mirimacs--rgb color)))))

(defun mirimacs--face-filter-p (filter window)
  (or (null filter) face-filters-always-match
      (and (eq (car-safe filter) :window)
           (equal (proper-list-p filter) 3)
           (symbolp (cadr filter))
           (let ((pair (assq (cadr filter) (window-parameters window))))
             (put (cadr filter) :filtered t)
             (and pair (eq (cdr pair) (caddr filter)))))))

(defun mirimacs--face-color (face attribute window seen)
  ;; A remapping replaces the face. A reference back to it uses the
  ;; original definition, as in (font-lock-keyword-face bold font-lock-keyword-face).
  (cond
   ((null face) nil)
   ((stringp face)
    (mirimacs--face-color (intern-soft face) attribute window seen))
   ((symbolp face)
    (let ((entry (and (not (memq face seen)) (assq face face-remapping-alist))))
      (cond (entry (mirimacs--face-color (cdr entry) attribute window (cons face seen)))
            ((and (eq attribute :foreground) (mirimacs--palette-face-p face))
             (symbol-name face))
            ((facep face) (mirimacs--color (face-attribute face attribute nil t))))))
   ((and (consp face) (not (memq face seen)))
    (let ((visited (cons face seen)))
      (cond
       ((eq (car face) (if (eq attribute :foreground) 'foreground-color 'background-color))
        (mirimacs--color (cdr face)))
       ((not (proper-list-p face)) nil)
       ((eq (car face) :filtered)
        (when (mirimacs--face-filter-p (cadr face) window)
          (mirimacs--face-color (caddr face) attribute window visited)))
       ((keywordp (car face))
        (or (mirimacs--color (plist-get face attribute))
            (mirimacs--face-color (plist-get face :inherit) attribute window visited)))
       (t (catch 'found
            (dolist (item face)
              (let ((color (mirimacs--face-color item attribute window visited)))
                (when color (throw 'found color)))))))))))

(defun mirimacs--display-face (face &optional window)
  (save-match-data
    (let ((fg (mirimacs--face-color face :foreground window nil))
          (bg (mirimacs--face-color face :background window nil)))
      (if bg (js-array fg bg) fg))))

(defun mirimacs--fontify (start end)
  ;; The hosts redisplay after input. Finish pending syntax invalidation
  ;; here so changes in string or comment delimiters reach following lines.
  (save-match-data
    (when (and (bound-and-true-p jit-lock-context-unfontify-pos)
               (< jit-lock-context-unfontify-pos (point-max)))
      (jit-lock-context-fontify))
    (font-lock-ensure start end)))

(defun mirimacs--default-temporary-directory ()
  ;; A Node host's temp directory can be on another volume or outside
  ;; the mount. The browser has its own /tmp/ directory.
  (miriel-target-case
   (:node
    (catch 'found
      ;; The editor passes a limited environment to subprocesses. Ask
      ;; Node for the system default without exporting more variables.
      (dolist (dir (list (getenv "TMPDIR") (getenv "TMP") (getenv "TEMP")
                         (js-invoke (js-invoke (js-global "process")
                                               "getBuiltinModule" "node:os")
                                    "tmpdir")))
        (when (and dir (file-name-absolute-p dir)
                   (condition-case nil (file-accessible-directory-p dir) (file-error nil)))
          (throw 'found (file-name-as-directory (expand-file-name dir)))))
      "/tmp/"))
   (:browser "/tmp/")))

;; Keep the host-aware expression when cus-start installs the other
;; properties and queues this option for initialization after mounting.
(put 'temporary-file-directory 'standard-value '((mirimacs--default-temporary-directory)))

(defvar mirimacs--delayed-options nil
  "Options from the saved editor to reevaluate after --init-directory.")

(defun mirimacs--initialize-paths ()
  ;; Follow normal-top-level once the editor has a home and a filesystem.
  ;; Setting the marker also lets later libraries use custom-initialize-delay.
  (setq abbreviated-home-dir nil
        read-file-name-completion-ignore-case
        (file-name-case-insensitive-p default-directory))
  (when (listp custom-delayed-init-variables)
    (setq mirimacs--delayed-options (reverse custom-delayed-init-variables)))
  (let ((user-emacs-directory-warning nil))
    (mapc #'custom-reevaluate-setting mirimacs--delayed-options))
  (setq custom-delayed-init-variables t)
  ;; Eshell was preloaded before the host's paths were available. Let
  ;; Eshell create its private directory when the user starts a shell.
  (let ((noninteractive t))
    (dolist (option '(eshell-directory-name eshell-aliases-file eshell-binary-suffixes
                      eshell-history-file-name eshell-last-dir-ring-file-name
                      eshell-login-script eshell-rc-script eshell-no-grep-available))
      (when (get option 'standard-value)
        (custom-reevaluate-setting option)))
    (miriel-target-case
     (:node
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
    (command-execute cmd)))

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

(defun mirimacs--dired-directory (command label switches)
  (let ((dir default-directory))
    (mirimacs--prompt
     label
     (lambda (value)
       (funcall command (if (equal value "") dir (substitute-in-file-name value))
                (unless (equal switches "") switches)))
     #'mirimacs--complete-file)))

(defun mirimacs--read-dired (command label prefix)
  ;; Follow dired-read-dir-and-switches without a recursive minibuffer.
  (if prefix
      (mirimacs--prompt
       "Dired listing switches: "
       (lambda (switches) (mirimacs--dired-directory command label switches)))
    (mirimacs--dired-directory command label nil)))

(defun mirimacs--dired (&optional prefix)
  (interactive "P")
  (mirimacs--read-dired #'dired "Dired (directory): " prefix))

(defun mirimacs--dired-other-window (&optional prefix)
  (interactive "P")
  (mirimacs--read-dired #'dired-other-window "Dired in other window (directory): " prefix))

;; Count only command loops. Search and callback prompts also display
;; text in the echo area, but have no recursive edit to return from.
(defvar mirimacs--recursive-edits nil)

(defun recursion-depth ()
  "Return the current depth of recursive edits, including minibuffer reads."
  (length mirimacs--recursive-edits))

(defun exit-recursive-edit ()
  "Exit the innermost recursive edit or minibuffer."
  (interactive)
  (unless mirimacs--recursive-edits (user-error "No recursive edit is in progress"))
  (throw 'exit nil))

(defun abort-recursive-edit ()
  "Quit the command that requested the innermost recursive edit or minibuffer."
  (interactive)
  (unless mirimacs--recursive-edits (user-error "No recursive edit is in progress"))
  (throw 'exit t))

(defun mirimacs--finish-recursive-edit (exit)
  ;; The exit catch is gone but the editing level is still active.
  ;; An exit function can throw again to leave an enclosing level.
  (cond ((eq exit t) (signal 'quit nil))
        ((stringp exit) (signal 'error (list exit)))
        ((functionp exit) (funcall exit)))
  nil)

(defun recursive-edit ()
  "Run a nested command loop until a command exits the recursive edit."
  (interactive)
  (let ((mirimacs--recursive-edits (cons 'edit mirimacs--recursive-edits))
        (saved (unless (eq (current-buffer) (window-buffer)) (current-buffer)))
        (standard-input t) (standard-output t) (inhibit-redisplay nil))
    (unwind-protect
        (mirimacs--finish-recursive-edit (catch 'exit (mirimacs--command-loop)))
      (when (buffer-live-p saved) (set-buffer saved)))))

;; Read in the minibuffer's actual buffer and run the local command map.
;; GNU minibuffer.el supplies completion, history navigation and exit
;; commands. Each wait yields to the same display dispatcher as Quail.
(defvar minibuffer-history-variable 'minibuffer-history)
(defvar minibuffer-history-position nil)
(defvar minibuffer-prompt-properties '(read-only t))
(defvar minibuffer-default nil)
(defvar minibuffer-setup-hook nil)
(defvar minibuffer-exit-hook nil)
(defvar minibuffer-message-timeout 2)
(defvar history-add-new-input t)
(defvar read-minibuffer-restore-windows t)
(defvar read-hide-char nil)
(miriel-target-case
 (:node (defvar mirimacs--batch-input nil))
 (:browser nil))
(defvar enable-recursive-minibuffers nil)
(defvar read-buffer-function nil)
(defvar read-buffer-completion-ignore-case nil)
(defvar buffer-name-history nil)
(defvar last-event-frame nil)
(defvar mirimacs--prompt-window nil)
(defvar mirimacs--prompt-text nil)

(defun minibuffer-selected-window () mirimacs--prompt-window)
(defun minibuffer-prompt () mirimacs--prompt-text)
(defun innermost-minibuffer-p (&optional buffer)
  (and (minibufferp buffer t)
       (eq (or buffer (current-buffer)) (window-buffer (minibuffer-window)))))
(defun minibuffer-innermost-command-loop-p (&optional buffer)
  (and (eq (car mirimacs--recursive-edits) 'minibuffer) (innermost-minibuffer-p buffer)))
(defun minibuffer-prompt-end ()
  (if (and (minibufferp) (get-char-property (point-min) 'field))
      (field-end (point-min)) (point-min)))
(defun minibuffer-contents () (buffer-substring (minibuffer-prompt-end) (point-max)))
(defun minibuffer-contents-no-properties ()
  (buffer-substring-no-properties (minibuffer-prompt-end) (point-max)))

(define-error 'minibuffer-quit "Quit" 'quit)
(define-error 'inhibited-interaction "User interaction while inhibited")
(defun abort-minibuffers ()
  (interactive)
  (unless (innermost-minibuffer-p) (error "Not in a minibuffer"))
  (minibuffer-quit-recursive-edit))

(defun mirimacs--display-minibuffer ()
  ;; Apply string replacements before publishing the echo area. In
  ;; particular, read-passwd puts a separate display string on each char.
  (let* ((start (minibuffer-prompt-end))
         (cursor (- (point) start))
         (end (point-max))
         pieces)
    (while (< start end)
      (let ((next (next-single-property-change start 'display nil end))
            (display (get-text-property start 'display)))
        (if (stringp display)
            (progn
              (push display pieces)
              (when (> (point) start)
                (setq cursor (+ cursor (length display) (- start (min (point) next))))))
          (push (buffer-substring-no-properties start next) pieces))
        (setq start next)))
    (when (overlayp minibuffer--message-overlay)
      (push (overlay-get minibuffer--message-overlay 'after-string) pieces))
    (mirimacs--minibuffer-view (minibuffer-prompt) (apply #'concat (nreverse pieces)) cursor)))

(defun mirimacs--read-key-loop ()
  (let ((last-command nil) (this-command nil) (last-command-event nil)
        (real-last-command nil) (real-this-command nil)
        (prefix-arg nil) (current-prefix-arg nil)
        (mini (minibuffer-window)))
    (catch 'exit
      ;; Entering the recursive command loop finishes the command that
      ;; opened the minibuffer, before its first key sequence is read.
      (run-hooks 'post-command-hook)
      (while t
        (mirimacs--display-minibuffer)
        ;; Leave the editing window selected while the display takes
        ;; its snapshot. Read keys against the minibuffer's local map.
        (let* ((keys (unwind-protect
                         (progn
                           (select-window mirimacs--prompt-window t)
                           (with-current-buffer (window-buffer mini)
                             (prog1 (read-key-sequence-vector nil)
                               ;; A paste may have advanced point while
                               ;; the minibuffer window was unselected.
                               (set-window-point mini (point)))))
                       (select-window mini t)))
               (cmd (if (zerop (length keys)) (throw 'exit nil) (key-binding keys))))
          (setq num-input-keys (1+ num-input-keys))
          (setq last-command-event (aref keys (1- (length keys))) this-command cmd real-this-command cmd)
          (run-hooks 'pre-command-hook)
          (when this-command
            (condition-case err (command-execute this-command nil keys)
              (error (minibuffer-message "%s" (error-message-string err)))))
          (run-hooks 'post-command-hook)
          (setq last-command this-command real-last-command real-this-command))))))

(defun mirimacs--edit-minibuffer (prompt text pos map default inherit)
  (let ((origin-dir default-directory)
        (origin-window (selected-window))
        (mirimacs--recursive-edits (cons 'minibuffer mirimacs--recursive-edits))
        (windows (window-list nil 'nomini))
        (input-method (and inherit current-input-method))
        (allow-props minibuffer-allow-text-properties)
        (inhibit-read-only nil)
        (minibuffer-completing-file-name
         (and minibuffer-completing-file-name
              (not (eq minibuffer-completing-file-name 'lambda)) 'lambda)))
    (save-current-buffer
      (unwind-protect
          (progn
            (select-window (minibuffer-window) t)
            (let ((inhibit-read-only t) (inhibit-modification-hooks t))
              (erase-buffer)
              (delete-all-overlays))
            (minibuffer-mode)
            (setq default-directory origin-dir)
            (insert (apply #'propertize prompt 'field t 'front-sticky t
                           'rear-nonsticky t minibuffer-prompt-properties))
            (insert text)
            (when pos (forward-char (- (max 1 pos) 1 (length text))))
            (use-local-map map)
            (when (stringp input-method) (activate-input-method input-method))
            (let ((minibuffer-default default))
              (unwind-protect
                  (progn
                    (setq buffer-undo-list nil)
                    (run-hooks 'minibuffer-setup-hook)
                    (mirimacs--finish-recursive-edit (mirimacs--read-key-loop))
                    (if (or allow-props minibuffer-allow-text-properties)
                        (minibuffer-contents) (minibuffer-contents-no-properties)))
                (condition-case err (run-hooks 'minibuffer-exit-hook)
                  (error (message "Error in minibuffer-exit-hook: %s"
                                  (error-message-string err)))))))
        (unwind-protect
            (with-current-buffer (window-buffer (minibuffer-window))
              (let ((inhibit-read-only t) (inhibit-modification-hooks t))
                (erase-buffer))
              (delete-all-overlays)
              (minibuffer-inactive-mode))
          (when (window-live-p origin-window)
            (select-window origin-window t))
          (when read-minibuffer-restore-windows
            (let ((mirimacs--completion-window (get-buffer-window "*Completions*")))
              (unless (memq mirimacs--completion-window windows)
                (mirimacs--hide-completions)))))))))

(defun mirimacs--read-batch-line (prompt)
  ;; Only the Node launcher supplies stdin. An embedded batch editor
  ;; still prints the prompt and sees EOF without waiting for key events.
  (let ((reader (miriel-target-case (:node mirimacs--batch-input) (:browser nil))))
    (unless reader
      (princ prompt t)
      (when (characterp read-hide-char) (terpri t)))
    (or (and reader (funcall reader prompt))
        (signal 'end-of-file '("Error reading from stdin")))))

(defun mirimacs--read-from-minibuffer (prompt &optional initial keymap read hist default inherit)
  (when inhibit-interaction (signal 'inhibited-interaction nil))
  (when (and (active-minibuffer-window) (not enable-recursive-minibuffers))
    (user-error "Command attempted to use minibuffer while in minibuffer"))
  (unless (stringp prompt) (signal 'wrong-type-argument (list 'stringp prompt)))
  (unless (or (not keymap) (keymapp keymap))
    (signal 'wrong-type-argument (list 'keymapp keymap)))
  (let* ((text (if (consp initial) (car initial) (or initial "")))
         (pos (cdr-safe initial))
         ;; A keyboard macro drives the ordinary minibuffer even in
         ;; batch mode. Rebinding noninteractive doesn't change stdin.
         (batch (and mirimacs--batch-output (not executing-kbd-macro)))
         (minibuffer-history-variable (or (if (symbolp hist) hist (car-safe hist))
                                          'minibuffer-history))
         (minibuffer-history-position (or (cdr-safe hist) 0))
         (mirimacs--prompt-text prompt)
         (mirimacs--prompt-window (if (window-minibuffer-p)
                                      mirimacs--prompt-window (selected-window))))
    (unless (stringp text) (signal 'wrong-type-argument (list 'stringp text)))
    (unless (or (not pos) (fixnump pos)) (signal 'wrong-type-argument (list 'fixnump pos)))
    (unless (or batch (boundp minibuffer-history-variable)) (set minibuffer-history-variable nil))
    (let* ((result (if batch (mirimacs--read-batch-line prompt)
                     (mirimacs--read-in-minibuffer prompt text pos (or keymap minibuffer-local-map)
                                                   default inherit)))
           (value (if (equal result "") (if (consp default) (car default) default) result)))
      (when (and (not batch) (stringp value) history-add-new-input (not (eq minibuffer-history-variable t)))
        (add-to-history minibuffer-history-variable value))
      (if read
          (let* ((source (if (stringp value) value result))
                 (object (if (equal source "") (signal 'end-of-file nil)
                           (read-from-string source))))
            (unless (string-match-p "\\`[ \t\n]*\\'" (substring source (cdr object)))
              (signal 'invalid-read-syntax '("Trailing garbage following expression")))
            (car object))
        result))))

(defun read-string (prompt &optional initial hist default inherit)
  (let* ((minibuffer-completion-table nil)
         (val (read-from-minibuffer prompt initial nil nil hist default inherit)))
    (if (and (equal val "") default) (if (consp default) (car default) default) val)))

(defun mirimacs--read-symbol (prompt default predicate hist)
  (let ((name (completing-read prompt obarray predicate t nil hist
                               (if (and default (symbolp default)) (symbol-name default) default))))
    (and name (intern name))))
(defun read-variable (prompt &optional default)
  (mirimacs--read-symbol prompt default #'custom-variable-p 'custom-variable-history))
(defun read-command (prompt &optional default)
  (mirimacs--read-symbol prompt default #'commandp nil))

(defun internal-complete-buffer (string pred action)
  (if (eq action 'metadata) '(metadata (category . buffer) (cycle-sort-function . identity))
    (let ((table (mapcar (lambda (buf) (cons (buffer-name buf) buf)) (buffer-list))))
      (cond ((not action) (try-completion string table pred))
            ((eq action 'lambda) (test-completion string table pred))
            ((eq action t)
             (let* ((values (all-completions string table pred))
                    (visible (if (equal string "")
                                 (delq nil (mapcar (lambda (s) (unless (string-prefix-p " " s) s))
                                                   values))
                               values)))
               (if (and (null visible) (= (length values) (length table))) values visible)))))))

(defun read-buffer (prompt &optional default require predicate)
  (let ((completion-ignore-case read-buffer-completion-ignore-case)
        (def (if (bufferp default) (buffer-name default) default)))
    (if read-buffer-function
        (if predicate (funcall read-buffer-function prompt def require predicate)
          (funcall read-buffer-function prompt def require))
      (when def
        (setq prompt (format-prompt (string-trim-right prompt ":? ?") (or (car-safe def) def))))
      (completing-read prompt #'internal-complete-buffer predicate require nil 'buffer-name-history def))))

(defvar coding-system-history nil)

(defun read-coding-system (prompt &optional default)
  (let* ((completion-ignore-case t)
         (name (completing-read prompt coding-system-alist nil t nil 'coding-system-history
                                (if (symbolp default) (symbol-name default) default))))
    (unless (equal name "") (intern name))))

(defun read-non-nil-coding-system (prompt)
  (let ((name ""))
    (while (equal name "")
      (setq name (completing-read prompt coding-system-alist nil t nil 'coding-system-history)))
    (intern name)))

(defun mirimacs--read-argument (code prompt)
  (cond ((eq code ?a) (intern (completing-read prompt obarray #'fboundp t)))
        ((eq code ?b) (read-buffer prompt (if (minibufferp) (other-buffer) (current-buffer)) t))
        ((eq code ?B) (read-buffer prompt (other-buffer)))
        ((eq code ?C) (read-command prompt))
        ((eq code ?D) (read-file-name prompt nil default-directory 'lambda nil #'file-directory-p))
        ((eq code ?f) (read-file-name prompt nil nil 'lambda))
        ((eq code ?F) (read-file-name prompt))
        ((eq code ?G) (read-file-name prompt nil nil nil ""))
        ((eq code ?M) (read-string prompt nil nil nil t))
        ((memq code '(?n ?N)) (read-number prompt))
        ((eq code ?s) (read-string prompt))
        ((eq code ?S) (intern (read-string prompt)))
        ((eq code ?v) (read-variable prompt))
        ((eq code ?z) (read-coding-system prompt))
        ((eq code ?Z) (read-non-nil-coding-system prompt))
        ((eq code ?x) (read-minibuffer prompt))
        ((eq code ?X) (eval-minibuffer prompt))))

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

(defun mirimacs--read-input-method (label default callback)
  (mirimacs--prompt
   (format-prompt label default)
   (lambda (input)
     (let* ((name (if (equal input "") default input))
            (method (and name (car (assoc-string name input-method-alist t)))))
       (unless method (error "No valid input method is specified"))
       (add-to-history 'input-method-history method)
       (funcall callback method)))
   (lambda (input)
     (let ((completion-ignore-case t))
       (mirimacs--try-completion input input-method-alist)))))

(defun mirimacs--set-input-method ()
  (interactive)
  (mirimacs--read-input-method
   "Select input method" (or (car input-method-history) default-input-method)
   (lambda (method) (set-input-method method t))))

(defun mirimacs--toggle-input-method (&optional arg)
  (interactive "P")
  (let ((default (or (car input-method-history) default-input-method)))
    (if (and (not arg) (or current-input-method default))
        (toggle-input-method nil t)
      (when (and (equal current-input-method default) (cdr input-method-history))
        (setq default (cadr input-method-history)))
      (mirimacs--read-input-method
       "Input method" default
       (lambda (method)
         (if default-input-method (activate-input-method method)
           (set-input-method method t)))))))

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
  (when (and defining-kbd-macro (fboundp 'kmacro-keyboard-quit))
    (kmacro-keyboard-quit))
  (let (select-active-regions) (deactivate-mark))
  (setq defining-kbd-macro nil prefix-arg nil)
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
