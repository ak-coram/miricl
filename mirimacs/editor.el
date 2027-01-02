;;; mirimacs display and command-loop integration  -*- lexical-binding: t; -*-

;; Both displays use logical order. The standard bindings for
;; left-char and right-char consult these before moving point.
(setq visual-order-cursor-movement nil)

(setq initial-scratch-message ";; Die Grenzen meiner Sprache bedeuten die Grenzen meiner Welt.\n\n")

(defun mirimacs--initialize-scratch ()
  (funcall initial-major-mode)
  ;; On Node, GNU command-line-1 inserts the message after processing
  ;; startup actions. The browser has no command line.
  (miriel-target-case
   (:node nil)
   (:browser
    (when (and initial-scratch-message (zerop (buffer-size)))
      (let ((buffer-undo-list t))
        (insert (substitute-command-keys initial-scratch-message))
        (set-buffer-modified-p nil))))))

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

(defun mirimacs--ielm-process (mode)
  ;; IELM uses hexl only to keep a Comint process alive.  Use an
  ;; in-memory pipe for the bundled default and restore the program
  ;; name before running mode hooks, which might load hexl.el.
  (if (equal hexl-program-name "hexl")
      (progn
        (delay-mode-hooks
          (let ((hexl-program-name nil)) (funcall mode)))
        (run-mode-hooks))
    (funcall mode)))

(with-eval-after-load 'ielm
  (advice-add 'inferior-emacs-lisp-mode :around #'mirimacs--ielm-process))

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
  ;; Desktop compares the executable name with the editor launcher.
  ;; Node hosts the editor, so their names can differ. A file handler
  ;; can resolve the same PID on another host.
  (defun mirimacs--desktop-own-pid-p (pid)
    (and (eq pid (emacs-pid))
         (not (find-file-name-handler default-directory 'process-attributes))))

  (with-eval-after-load 'desktop
    (advice-add 'desktop--emacs-pid-running-p :before-until #'mirimacs--desktop-own-pid-p))

  ;; The first prompt runs tty echo setup before installing completion,
  ;; Pdb and FFAP helpers. Querying terminal attributes aborts that whole
  ;; request on a pipe. Readline's interactive Tab probe also needs a tty.
  (defun mirimacs--python-pipe-p ()
    (let ((process (get-buffer-process (current-buffer))))
      (and process (derived-mode-p 'inferior-python-mode)
           (not (or (process-tty-name process 'stdin)
                    (process-get process 'remote-tty)
                    (file-remote-p default-directory))))))

  (defvar python-shell-setup-code)
  (defun mirimacs--python-prompt (filter output)
    (if (or python-shell--first-prompt-received (not (mirimacs--python-pipe-p)))
        (funcall filter output)
      (let ((python-shell-setup-code ""))
        (funcall filter output))))

  (with-eval-after-load 'python
    (advice-add 'python-shell-comint-watch-for-first-prompt-output-filter
                :around #'mirimacs--python-prompt)
    (advice-add 'python-shell-completion-native-interpreter-disabled-p
                :before-until #'mirimacs--python-pipe-p))

  ;; A mounted editor may not contain the host's PATH directories.
  ;; Let Node resolve missing names for standalone foreground commands.
  ;; Eshell must own the process handles for subjobs and pipelines.
  (defun mirimacs--local-program-p (name _args)
    (not (or (file-name-directory name) (file-remote-p default-directory)
             (bound-and-true-p eshell-current-subjob-p)
             (bound-and-true-p eshell-in-pipeline-p)
             (eshell-search-path name))))

  (defun mirimacs--run-program (program &rest args)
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
 (:browser nil))

(defun mirimacs--color (color)
  (when (stringp color)
    (if mirimacs--canvas (mirimacs--rgb color) (tty-color-translate color))))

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

;; The display starts with an empty file name.  Keep the connected
;; user's home as the only completion for a bare tilde.
(defvar completion-fail-discreetly)
(defvar minibuffer-completing-file-name)
(defun mirimacs--file-name-table (input predicate action)
  (if (and (string-prefix-p "~" input) (not (file-name-directory input)))
      (complete-with-action action '("~/") input predicate)
    (completion-file-name-table input predicate action)))

(defun mirimacs--read-file-name (prompt &optional existing)
  (let ((completion-ignore-case read-file-name-completion-ignore-case)
        (minibuffer-completing-file-name t)
        (completion-fail-discreetly existing)
        ;; A dangling symlink is a valid source for rename-file.
        (require-match (and existing (lambda (path) (or (file-symlink-p path) (file-exists-p path)))))
        name)
    (while (or (null name) (and existing (equal name "")))
      (setq name (completing-read prompt #'mirimacs--file-name-table nil require-match
                                  nil 'file-name-history)))
    name))

(defun mirimacs--read-dired (label)
  (let* ((switches (when current-prefix-arg (read-string "Dired listing switches: ")))
         (dir (mirimacs--read-file-name label)))
    (list (if (equal dir "") default-directory (substitute-in-file-name dir))
          (unless (equal switches "") switches))))

(defun mirimacs--dired (directory switches)
  (interactive (mirimacs--read-dired "Dired (directory): "))
  (dired directory switches))

(defun mirimacs--dired-other-window (directory switches)
  (interactive (mirimacs--read-dired "Dired in other window (directory): "))
  (dired-other-window directory switches))

;; Count only command loops. Isearch also displays text in the echo
;; area, but has no recursive edit to return from.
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

(defun mirimacs--minibuffer-strings ()
  ;; At a shared boundary the preceding overlays close before the next
  ;; ones open. Higher priority strings go closer to their overlay's text.
  ;; Empty overlays can have both strings, including at the end of input.
  (let (strings)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (let ((window (overlay-get ov 'window)))
        (when (or (not (windowp window)) (eq window (minibuffer-window)))
          (let* ((start (overlay-start ov)) (end (overlay-end ov))
                 (priority (overlay-get ov 'priority))
                 (rank (if (fixnump priority) priority 0))
                 (before (overlay-get ov 'before-string))
                 (after (overlay-get ov 'after-string)))
            (when (and (= start end) (stringp before) (stringp after))
              (setq before (concat before after) after nil))
            (when (and (stringp before) (>= start (point-min)))
              (push (list start 1 rank start before) strings))
            (when (and (stringp after) (<= end (point-max)))
              (push (list end 0 (- rank) start after) strings))))))
    (sort strings
          (lambda (a b)
            (cond ((/= (car a) (car b)) (< (car a) (car b)))
                  ((/= (nth 1 a) (nth 1 b)) (< (nth 1 a) (nth 1 b)))
                  (t (< (nth 2 a) (nth 2 b))))))))

(defun mirimacs--string-cursor (string start)
  (let ((offset (- (point) start)) (i 0) found)
    (while (and (>= offset 0) (< i (length string)) (not found))
      (let ((value (get-text-property i 'cursor string)))
        (when (and value (if (integerp value) (< offset value) (zerop offset)))
          (setq found i)))
      (setq i (next-single-property-change i 'cursor string (length string))))
    found))

(defun mirimacs--display-minibuffer ()
  ;; Merge the prompt and input with display-only strings. Never insert
  ;; candidates in the buffer or expose text hidden by read-passwd.
  (let ((pos (point-min)) (end (point-max)) (input (minibuffer-prompt-end))
        (strings (mirimacs--minibuffer-strings))
        (size 0) (cursor 0) explicit pieces label)
    (while (or (< pos end) strings)
      (when (and (= pos input) (not label))
        (setq label (apply #'concat (nreverse pieces)) pieces nil))
      (let (text origin)
        (if (and strings (= pos (caar strings)))
            (let ((entry (pop strings)))
              (setq origin (nth 3 entry) text (nth 4 entry)))
          (let* ((limit (min (if strings (caar strings) end) (if (< pos input) input end)))
                 (next (next-single-property-change pos 'display nil limit))
                 (display (get-text-property pos 'display)))
            (if (stringp display)
                (setq text display origin pos)
              (setq text (buffer-substring pos next)))
            (when (and (<= pos (point)) (< (point) next))
              (setq cursor (+ size (if origin 0 (- (point) pos)))))
            (setq pos next)))
        (when (and origin (not explicit))
          (let ((index (mirimacs--string-cursor text origin)))
            (when index (setq explicit (+ size index)))))
        (push text pieces)
        (setq size (+ size (length text)))))
    (mirimacs--minibuffer-view (or label "") (apply #'concat (nreverse pieces))
                               (- (or explicit (if (= (point) end) size cursor)) (length label)))))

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
            (select-window origin-window t)))))))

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

(defun mirimacs--read-argument (code prompt &optional display)
  (cond ((and display (memq code '(?f ?F ?G)))
         (let ((name (mirimacs--read-file-name prompt (eq code ?f))))
           (when (equal name "") (error "File name required"))
           (expand-file-name name)))
        ((and display (memq code '(?b ?B)) (not read-buffer-function))
         ;; Supply the default without adding it to the display prompt.
         (let ((completion-ignore-case read-buffer-completion-ignore-case)
               (buffer (if (eq code ?b) (current-buffer) (other-buffer))))
           (completing-read prompt #'internal-complete-buffer nil (eq code ?b) nil
                            'buffer-name-history (buffer-name buffer))))
        ((eq code ?a) (intern (completing-read prompt obarray #'fboundp t)))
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

(defun mirimacs--emacs-version (&optional here)
  (interactive "P")
  ;; Put the image revision before the target so it fits in the echo area.
  (let ((system-configuration (format "mirimacs %s, %s"
                                      (mirimacs--runtime-version) system-configuration)))
    (funcall-interactively #'emacs-version here)))

(defun eval-expression (expression &optional insert-value)
  ;; Use GNU's reader and history, but send the value to the display.
  (interactive (list (read--expression "Eval: ")))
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
