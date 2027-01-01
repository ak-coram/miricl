;;; Node startup.  -*- lexical-binding: t; -*-

;; The saved image has already gone through loadup. Handle the relevant
;; initial options from emacs.c here and pass actions to GNU startup.el.
(defconst mirimacs--usage
  "Usage: mirimacs [--node-arg FLAG]... [OPTION-OR-FILENAME]...

  --node-arg FLAG          pass a leading flag to Node.js (also --node-arg=FLAG)
  --help                   display this help and exit
  --version                print the editor and runtime versions
  --mcp                    serve mirimacs Elisp sessions over stdin and stdout
  --swank, --slynk         serve SLIME or SLY on an OS-assigned loopback port
  --swank-port PORT        serve SLIME on the specified loopback port
  --slynk-port PORT        serve SLY on the specified loopback port
  --nrepl                  serve Clojure nREPL on an OS-assigned loopback port
  --nrepl-port PORT        serve Clojure nREPL on the specified loopback port
  --lsp-port PORT          serve Common Lisp LSP on the specified loopback port
  --lsp [--stdio]          serve Common Lisp LSP on stdin/stdout without a display
                           (optionally with --clientProcessId PID)
  --batch                  run without an interactive display
  --chdir DIR              change working directory before actions
  --init-directory DIR     use DIR for personal files, including DIR/init.el
  --script FILE            run an Emacs Lisp script in batch mode
  -x FILE                  run a script and exit with its final numeric value
  -Q, --quick              skip personal initialization
  -q, --no-init-file       skip personal initialization
  -nw, --no-window-system  use the terminal
  --profile-directory DIR  keep the desktop browser profile under DIR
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
    ("--no-splash") ("--no-desktop") ("--script") ("--kill") ("--profile-directory")
    ("--swank") ("--slynk") ("--swank-port") ("--slynk-port") ("--lsp-port")
    ("--nrepl") ("--nrepl-port")
    ("--lsp") ("--stdio") ("--clientProcessId")
    ("--directory" "-L") ("--load" "-l") ("--funcall" "-f" "-e")
    ("--eval") ("--execute") ("--file") ("--find-file") ("--visit") ("--insert")))

(defconst mirimacs--operands
  '("--chdir" "--init-directory" "--script" "-x" "--profile-directory"
    "--swank-port" "--slynk-port" "--nrepl-port" "--lsp-port" "--clientProcessId"
    "--load" "--eval" "--execute" "--insert" "--funcall"
    "--directory" "--find-file" "--visit" "--file"))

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
(defvar mirimacs--batch-sigint nil)

(defun mirimacs--remove-sigint-handler ()
  (when mirimacs--batch-sigint
    (js-invoke (js-global "process") "off" "SIGINT" mirimacs--batch-sigint)
    (setq mirimacs--batch-sigint nil)))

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
  (mirimacs--remove-sigint-handler)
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

(defun mirimacs--server-option (option value servers)
  (let ((kind (substring option 2 (and value -5)))
        (port 0))
    (when (assoc kind servers) (error "Specify only one server option for %s" kind))
    (when value
      (unless (and (string-match-p "\\`[0-9]\\{1,5\\}\\'" value)
                   (<= 1 (setq port (string-to-number value)) 65535))
        (error "%s must be an integer from 1 to 65535" option))
      (when (rassq port servers) (error "Enabled listeners need distinct ports")))
    (cons (cons kind port) servers)))

(defun mirimacs--load-init-file (file)
  ;; GNU startup relies on the C loader to set this before the first
  ;; form runs.  Use the exact Mirimacs source path, even for a dotfile.
  (setq user-init-file file)
  (condition-case err
      (when (file-regular-p file) (load file nil t t))
    (error
     (setq init-file-had-error t)
     (display-warning 'initialization
                      (format "Error loading %s: %s" file (error-message-string err))
                      :error))))

(defun mirimacs--initialize-user (explicit-directory)
  (let ((dir user-emacs-directory)
        (dotfile (unless explicit-directory (expand-file-name "~/.mirimacs"))))
    (setq init-file-user "" after-init-time nil)
    (mirimacs--load-init-file (expand-file-name "early-init.el" dir))
    (setq early-init-file user-init-file)
    (when (and package-enable-at-startup (not (bound-and-true-p package--activated))
               (file-directory-p package-user-dir))
      (package-activate-all))
    (run-hooks 'before-init-hook)
    (mirimacs--load-init-file
     (if (and dotfile (file-regular-p dotfile)) dotfile (expand-file-name "init.el" dir)))
    (setq after-init-time (current-time))
    (run-hooks 'after-init-hook 'delayed-warnings-hook)))

(defun mirimacs--list-library-directory (_operation file switches wildcard full)
  (ls-lisp--insert-directory file switches wildcard full))

(put 'mirimacs--list-library-directory 'operations '(insert-directory))

(defun mirimacs--dired-library-directory ()
  ;; Dired probes --dired before calling insert-directory.
  (when (eq (find-file-name-handler default-directory 'insert-directory)
            #'mirimacs--list-library-directory)
    (setq-local ls-lisp-use-insert-directory-program nil)))

(defun mirimacs--initialize-listings ()
  ;; The standalone POSIX launcher uses host paths.  Its read-only library
  ;; catalog is still inside the image, so only Lisp can list that tree.
  (when (and (equal path-separator ":") insert-directory-program
             (executable-find insert-directory-program))
    (setq ls-lisp-use-insert-directory-program t)
    (add-to-list 'file-name-handler-alist
                 '("\\`/\\.mirimacs\\(?:/\\|\\'\\)" . mirimacs--list-library-directory))
    (add-hook 'dired-before-readin-hook #'mirimacs--dired-library-directory)))

(defun mirimacs--startup (args tty graphical configure)
  (let (batch directory init-dir no-init script kill actions servers lsp stdio pid other)
    ;; Consume option operands together with their switch, so a literal
    ;; filename or Lisp argument that looks like a switch stays intact.
    (while args
      (let* ((arg (pop args))
             (split (and (string-prefix-p "--" arg) (string-match "=" arg)))
             (switch (if split (substring arg 0 split) arg))
             (option (if (and (string-prefix-p "-" switch) (not (equal switch "--")))
                         (mirimacs--option switch) switch))
             (takes-value (member option mirimacs--operands))
             (value (when takes-value
                      (cond (split (substring arg (1+ split))) (args (pop args))
                            (t (error "Missing argument for %s" switch))))))
        (when (and split (not takes-value) (assoc option mirimacs--options))
          (error "Unexpected argument for %s" switch))
        (unless (member option '("--lsp" "--stdio" "--clientProcessId" "--chdir"))
          (setq other t))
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
         ((member option '("--swank" "--slynk" "--nrepl" "--swank-port" "--slynk-port"
                           "--nrepl-port" "--lsp-port"))
          (unless (equal option switch) (error "Spell out %s to enable a listener" option))
          (setq servers (mirimacs--server-option option value servers)))
         ((equal option "--lsp")
          (when lsp (error "Duplicate --lsp"))
          (setq lsp t))
         ((equal option "--stdio")
          (when stdio (error "Duplicate --stdio"))
          (setq stdio t))
         ((equal option "--clientProcessId")
          (when pid (error "Duplicate --clientProcessId"))
          (unless (and (string-match-p "\\`[1-9][0-9]\\{0,9\\}\\'" value)
                       (<= (setq pid (string-to-number value)) 2147483647))
            (error "Expected a positive --clientProcessId")))
         ((equal option "--profile-directory")
          ;; Only the desktop host needs this path, before Chromium starts.
          (when (equal value "") (error "Empty directory for %s" switch)))
         ((member option '("--quick" "--no-init-file")) (setq no-init t))
         ((member option '("--no-window-system" "--no-site-lisp"
                           "--no-x-resources" "--no-site-file" "--no-splash" "--no-desktop")))
         ((member option '("--script" "-x"))
          (setq batch t script (list (if (equal option "-x") "-scripteval" "-scriptload") value)))
         ((equal arg "--")
          (push arg actions)
          (while args (push (pop args) actions)))
         (t (push (if takes-value option arg) actions)
            (when takes-value (push value actions))))))
    (when (and (or lsp stdio pid) (or other (not lsp)))
      (error "Use --lsp [--stdio] [--clientProcessId PID] [--chdir DIR] without other options"))
    (unless (or batch kill tty graphical lsp) (error "mirimacs requires a terminal or --batch"))
    (when batch (setq baud-rate 0))
    (when directory
      (let ((expanded (file-name-as-directory (expand-file-name directory))))
        (js-invoke (js-global "process") "chdir" directory)
        (setq default-directory expanded)))
    (when (or servers lsp)
      ;; Validate all options before granting the VM any listeners.
      (let* ((clj (assoc "nrepl" servers))
             (ports (mapcar #'cdr (remq clj servers)))
             ;; Give each VM only its own requested listeners.
             (bound (js-await (js-call configure (apply #'js-array ports) pid (cdr clj)))))
        (when lsp
          (throw 'mirimacs--exit (mirimacs--start-server "lsp" nil)))
        (dolist (entry (nreverse servers))
          (let* ((kind (car entry))
                 (port (if (eq entry clj) bound (mirimacs--start-server kind (cdr entry))))
                 (notice (format "%s listening on 127.0.0.1:%d" kind port)))
            (js-invoke (js-get (js-global "process") "stderr") "write" (concat notice "\n"))
            (when graphical (message "%s" notice))))))
    (when init-dir
      (setq user-emacs-directory (file-name-as-directory (expand-file-name init-dir)))
      (mirimacs--initialize-paths))
    (mirimacs--initialize-listings)
    (setq noninteractive batch
          mirimacs--tty-type (and tty (not batch) (getenv "TERM"))
          mirimacs--batch-output batch
          command-line-default-directory default-directory
          command-line-processed t
          inhibit-startup-screen t
          command-line-args (cons (concat invocation-directory invocation-name)
                                  (append script (nreverse actions) (when kill '("--kill")))))
    (unless (or batch no-init)
      ;; Only the desktop has attached its display during initialization.
      (let ((mirimacs--compilation-progress (and graphical t)))
        (mirimacs--initialize-user init-dir)))
    (let ((inhibit-startup-buffer-menu t))
      (if batch
          (let ((mirimacs--batch-sigint (mirimacs--sigint-handler)))
            (unwind-protect
                (progn
                  (js-invoke (js-global "process") "on" "SIGINT" mirimacs--batch-sigint)
                  (handler-bind ((error #'mirimacs--batch-error))
                    (command-line-1 (cdr command-line-args))))
              (mirimacs--remove-sigint-handler)))
        (command-line-1 (cdr command-line-args))))
    (if batch (kill-emacs 0)
      (run-hooks 'emacs-startup-hook 'window-setup-hook)
      ;; The first command loop runs deferred mode hooks before it
      ;; waits for the user's first key.
      (when buffer-file-name (run-hooks 'post-command-hook)))))

(defun mirimacs--launch (arguments tty exit-function input-function &optional graphical-program configure)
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
        (let ((program (or graphical-program (js-get (js-get (js-global "process") "argv") 1))))
          (setq invocation-directory (file-name-directory program)
                invocation-name (file-name-nondirectory program))
          (when (equal invocation-name "npm-run.mjs")
            (setq invocation-name "node.mjs")))
        (dotimes (i (js-get arguments "length")) (push (js-get arguments i) args))
        (let ((status (catch 'mirimacs--exit
                        (mirimacs--startup (nreverse args) tty graphical-program configure))))
          (js-object "terminal" (and (null graphical-program) (null status))
                     "status" (or status 0))))
    (error (js-object "error" (error-message-string err)))))

(defun mirimacs--launcher ()
  (js-callback #'mirimacs--launch t))
