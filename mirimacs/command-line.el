;;; Node terminal startup.  -*- lexical-binding: t; -*-

;; The saved image has already gone through loadup. Handle the relevant
;; initial options from emacs.c here and pass actions to GNU startup.el.
(defconst mirimacs--usage
  "Usage: mirimacs [--node-arg FLAG]... [OPTION-OR-FILENAME]...

  --node-arg FLAG          pass a leading flag to Node.js (also --node-arg=FLAG)
  --help                   display this help and exit
  --version                print the editor and runtime versions
  --mcp                    serve mirimacs Elisp sessions over stdin and stdout
  --batch                  run without an interactive display
  --chdir DIR              change working directory before actions
  --init-directory DIR     set user-emacs-directory
  --script FILE            run an Emacs Lisp script in batch mode
  -x FILE                  run a script and exit with its final numeric value
  -Q, --quick              skip initialization (the default)
  -q, --no-init-file       skip personal initialization
  -nw, --no-window-system  use the terminal
  --no-site-file, -nsl, --no-site-lisp, --no-x-resources, --no-splash,
  --no-desktop             skip these startup facilities (already disabled)

  FILE, --file FILE, --find-file FILE, --visit FILE
                           visit FILE
  +LINE[:COLUMN]           position point in the next file (one-based)
  -L, --directory DIR      prepend DIR to load-path, or append with :DIR
                           (use ;DIR on Windows)
  -l, --load FILE          load an Emacs Lisp file
  -f, --funcall FUNC       call a Lisp function
  --eval EXPR, --execute EXPR
                           evaluate one Lisp expression
  --insert FILE            insert file contents at point
  --kill                   exit after processing the actions
  --                       treat all following arguments as filenames
")

(defconst mirimacs--options
  '(("--help" "-h") ("--version") ("--batch") ("--chdir") ("--init-directory")
    ("--quick" "-Q") ("--no-init-file" "-q") ("--no-window-system" "-nw")
    ("--no-site-lisp" "-nsl") ("--no-x-resources") ("--no-site-file")
    ("--no-splash") ("--no-desktop") ("--script") ("--kill")
    ("--directory" "-L") ("--load" "-l") ("--funcall" "-f" "-e")
    ("--eval") ("--execute") ("--file") ("--find-file") ("--visit") ("--insert")))

(defun mirimacs--option (arg)
  (if (string-prefix-p "--" arg)
      (let ((match (try-completion arg mirimacs--options)))
        (cond ((eq match t) arg)
              ((and match (assoc match mirimacs--options)) match)
              (match (error "Ambiguous option %s" arg))
              ;; A package can add entries to command-switch-alist.
              (t arg)))
    (or (car (assoc (concat "-" arg) mirimacs--options))
        (car (catch 'found
               (dolist (entry mirimacs--options)
                 (when (member arg (cdr entry)) (throw 'found entry)))))
        arg)))

(defvar mirimacs--exit-function nil)
(defun kill-emacs (&optional exit-data restart)
  (interactive)
  (when restart (error "Restarting the editor is unavailable"))
  (if (not noninteractive)
      (run-hooks 'kill-emacs-hook)
    ;; As in safe_run_hooks, one bad batch hook must not prevent the
    ;; others from running or replace the process exit status.
    (let ((inhibit-quit t))
      (run-hook-wrapped
       'kill-emacs-hook
       (lambda (fn)
         (condition-case err (funcall fn)
           (t (message "Error in kill-emacs-hook (%S): %S" fn err)
              (remove-hook 'kill-emacs-hook fn
                           (and (local-variable-p 'kill-emacs-hook)
                                (consp kill-emacs-hook) (memq fn kill-emacs-hook)))))
         nil))))
  (if mirimacs--exit-function
      ;; Exiting the process ends execution here.  Throwing to the
      ;; launcher would run unwind-protect cleanups after kill-emacs.
      (js-await (js-call mirimacs--exit-function (if (integerp exit-data) exit-data 0)))
    (mirimacs--quit)))

(defvar backtrace-on-error-noninteractive t)

(defun mirimacs--batch-error (err)
  ;; As in keyboard.c, run the early debugger before unwinding the
  ;; failing call and its dynamic bindings.  Keep stdout for the script
  ;; and let the launcher report the original error even if printing fails.
  (when backtrace-on-error-noninteractive
    (ignore-errors
      (let ((inhibit-message nil)
            (trace (let ((inhibit-message t) (print-circle t))
                     (with-output-to-string
                       (debug--early err #'mirimacs--batch-error)))))
        (message "%s" (replace-regexp-in-string "[\x00-\x09\x0b-\x1f\x7f-\u009f]" "?" trace))))))

(defun mirimacs--startup (args tty)
  (let (batch directory init-dir script kill actions)
    ;; Consume option operands together with their switch, so a literal
    ;; filename or Lisp argument that looks like a switch stays intact.
    (while args
      (let* ((arg (pop args))
             (split (and (string-prefix-p "--" arg) (string-match "=" arg)))
             (switch (if split (substring arg 0 split) arg))
             (option (if (and (string-prefix-p "-" switch) (not (equal switch "--")))
                         (mirimacs--option switch) switch))
             (takes-value (member option '("--chdir" "--init-directory" "--script" "-x"
                                            "--load" "--eval" "--execute" "--insert" "--funcall"
                                            "--directory" "--find-file" "--visit" "--file")))
             (value (when takes-value
                      (cond (split (substring arg (1+ split))) (args (pop args))
                            (t (error "Missing argument for %s" switch))))))
        (when (and split (not takes-value) (assoc option mirimacs--options))
          (error "Unexpected argument for %s" switch))
        (cond
         ((equal option "--help") (princ mirimacs--usage) (throw 'mirimacs--exit 0))
         ((equal option "--version")
          (princ (format "mirimacs (GNU Emacs Lisp %s) on miricl %s\n"
                         emacs-version (mirimacs--runtime-version)))
          (throw 'mirimacs--exit 0))
         ((equal option "--batch") (setq batch t))
         ((equal option "--kill") (setq kill t))
         ((equal option "--chdir") (setq directory value))
         ((equal option "--init-directory") (setq init-dir value))
         ((member option '("--quick" "--no-init-file" "--no-window-system" "--no-site-lisp"
                           "--no-x-resources" "--no-site-file" "--no-splash" "--no-desktop")))
         ((member option '("--script" "-x"))
          (setq batch t script (list (if (equal option "-x") "-scripteval" "-scriptload") value)))
         ((equal arg "--")
          (push arg actions)
          (while args (push (pop args) actions)))
         (t (push (if takes-value option arg) actions)
            (when takes-value (push value actions))))))
    (unless (or batch kill tty) (error "mirimacs requires a terminal or --batch"))
    (when batch (setq baud-rate 0))
    (when directory
      (let ((expanded (file-name-as-directory (expand-file-name directory))))
        (js-invoke (js-global "process") "chdir" directory)
        (setq default-directory expanded)))
    (when init-dir
      (setq user-emacs-directory (file-name-as-directory (expand-file-name init-dir)))
      (mirimacs--initialize-paths))
    (setq noninteractive batch
          mirimacs--tty-type (and tty (not batch) (getenv "TERM"))
          mirimacs--batch-output batch
          command-line-default-directory default-directory
          command-line-processed t
          inhibit-startup-screen t
          command-line-args (cons (concat invocation-directory invocation-name)
                                  (append script (nreverse actions) (when kill '("--kill")))))
    (let ((initial-scratch-message nil)
          (inhibit-startup-buffer-menu t))
      (if batch
          (handler-bind ((error #'mirimacs--batch-error))
            (command-line-1 (cdr command-line-args)))
        (command-line-1 (cdr command-line-args))))
    (when batch (kill-emacs 0))))

(defun mirimacs--launch (arguments tty exit-function input-function)
  (condition-case err
      (let ((mirimacs--exit-function exit-function)
            (mirimacs--batch-input
             (lambda (prompt)
               (js-await (js-call input-function prompt
                                  (and (characterp read-hide-char)
                                       (char-to-string read-hide-char))))))
            args)
        ;; Use the actual launcher for Lisp programs that reinvoke the
        ;; editor. The npm shim restarts in npm-run.mjs for Node flags.
        (let ((program (js-get (js-get (js-global "process") "argv") 1)))
          (setq invocation-directory (file-name-directory program)
                invocation-name (file-name-nondirectory program))
          (when (equal invocation-name "npm-run.mjs")
            (setq invocation-name "node.mjs")))
        (dotimes (i (js-get arguments "length")) (push (js-get arguments i) args))
        (let ((status (catch 'mirimacs--exit (mirimacs--startup (nreverse args) tty))))
          (js-object "terminal" (null status) "status" (or status 0))))
    (error (js-object "error" (error-message-string err)))))

(defun mirimacs--launcher ()
  (js-callback #'mirimacs--launch t))
