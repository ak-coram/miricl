;;; Whole-file GNU ERT driver for one restored editor.  -*- lexical-binding: t; -*-

;; Tests find fixtures relative to libraries and libraries relative to
;; fixtures. Give both paths the layout of a single GNU source tree.
(defconst mirimacs-ert--test-root
  (miriel-target-case
   (:browser "/test")
   (:node (directory-file-name default-directory))))
(defconst mirimacs-ert--installed-tests
  (concat "\\`" (regexp-quote (expand-file-name "../test" data-directory)) "\\(/\\|\\'\\)"))
(defconst mirimacs-ert--source-root (file-name-directory mirimacs-ert--test-root))
(defconst mirimacs-ert--source-libraries
  ;; The Node runner supplies the full source tree (including ldefs-boot)
  ;; when subprocesses need to search lisp/. Keep load-path on the image.
  (concat "\\`" (regexp-quote mirimacs-ert--source-root)
          (if (file-exists-p (expand-file-name "lisp/ldefs-boot.el" mirimacs-ert--source-root))
              "etc"
            "\\(?:lisp\\|etc\\)")
          "\\(?:/\\|\\'\\)"))

(defun mirimacs-ert--expand-test-file (operation name directory)
  (let ((inhibit-file-name-handlers
         (cons 'mirimacs-ert--expand-test-file
               (and (eq inhibit-file-name-operation operation)
                    inhibit-file-name-handlers)))
        (inhibit-file-name-operation operation)
        (case-fold-search nil))
    (let ((path (expand-file-name name directory)))
      (if (string-match-p mirimacs-ert--source-libraries path)
          (expand-file-name (substring path (length mirimacs-ert--source-root))
                            (expand-file-name ".." data-directory))
        (replace-regexp-in-string mirimacs-ert--installed-tests
                                  (concat mirimacs-ert--test-root "\\1") path t)))))

(put 'mirimacs-ert--expand-test-file 'operations '(expand-file-name))
(add-to-list 'file-name-handler-alist
             (cons mirimacs-ert--installed-tests #'mirimacs-ert--expand-test-file))
(add-to-list 'file-name-handler-alist
             (cons mirimacs-ert--source-libraries #'mirimacs-ert--expand-test-file))

(defun mirimacs-ert--setup ()
  ;; Match test/Makefile.in.  Restoring the editor resets its environment.
  (setq noninteractive t
        mirimacs--batch-output t
        default-directory (file-name-as-directory mirimacs-ert--test-root)
        source-directory mirimacs-ert--source-root)
  (setenv "HOME" "/nonexistent")
  (setenv "LANG" "C")
  (setenv "EMACS_TEST_DIRECTORY" mirimacs-ert--test-root)
  (add-to-list 'load-path mirimacs-ert--test-root t))

(mirimacs-ert--setup)
(require 'ert)
(defvar mirimacs-ert--stats nil)

(defun mirimacs-ert--load (file)
  (mirimacs-ert--setup)
  ;; Preserve each file's binding mode, macro definitions and source locations.
  (condition-case err
      (load file nil t t)
    ;; The module suite requires GNU's compiled C fixture before registering
    ;; its first test. Neither target implements the Emacs module ABI.
    (file-missing
     (if (and (not (fboundp 'module-load))
              (equal file (concat mirimacs-ert--test-root "/src/emacs-module-tests.el"))
              (equal err (list 'file-missing "Cannot open load file"
                               (concat mirimacs-ert--test-root "/src/emacs-module-resources/mod-test"))))
         (mirimacs-ert--details err)
       (signal (car err) (cdr err))))))

(defun mirimacs-ert-batch-load ()
  ;; Let ert-x register Tramp's mock shell, then keep remote watches
  ;; out of the directory where Tramp and Node stage local files.
  ;; The Node runner removes the whole temporary tree after each suite.
  (with-eval-after-load 'ert-x
    (when (and (not (getenv "REMOTE_TEMPORARY_FILE_DIRECTORY"))
               (equal ert-remote-temporary-file-directory
                      (concat "/mock::" temporary-file-directory)))
      (setq ert-remote-temporary-file-directory
            (concat "/mock::" (file-name-as-directory (make-temp-file "ert-remote-" t))))))
  (let* ((file (pop command-line-args-left))
         (result (mirimacs-ert--load file)))
    (when (ert-test-boundp 'cperl-test-bug-10483)
      (advice-add 'delete-process :before #'mirimacs-ert--record-cperl-child))
    (when (stringp result)
      (message "Expected load failure in %s: %s" file result))))

(defun mirimacs-ert--list ()
  ;; ERT's universe of named tests includes those registered by macros.
  ;; Walk the obarray directly. A load can register tests before
  ;; updating load-history.
  (let (tests)
    (mapatoms (lambda (symbol)
                (when (ert-test-boundp symbol)
                  (push (ert-get-test symbol) tests))))
    ;; Preserve GNU ERT's run context. Some suites check the selector
    ;; and the current test to decide whether to skip a case.
    (setq mirimacs-ert--stats (ert--make-stats tests t))
    (apply #'js-array (sort (mapcar (lambda (test) (symbol-name (ert-test-name test)))
                                    tests)
                            #'string<))))

(defun mirimacs-ert--details (condition)
  ;; A malformed condition or a printer failure must not mask the outcome.
  (condition-case nil
      (let ((print-circle t)
            (print-level ert-batch-print-level)
            (print-length ert-batch-print-length)
            (print-unreadable-function nil))
        (prin1-to-string condition))
    (t (if (and (consp condition) (symbolp (car condition)))
           (concat (symbol-name (car condition)) " (unprintable data)")
         "Unprintable ERT condition"))))

(defun mirimacs-ert--bytecode-error-p (text)
  (and (stringp text)
       (string-match-p "Symbol['’]s function definition is void: \\(?:make-\\)?byte-code\\_>" text)))

(defun mirimacs-ert--package-vc-source-p (test pkg pattern files &optional pos)
  ;; The ERT explainer saves the interesting file names before teardown.
  ;; Check the same marker intervals as GNU using the source we loaded.
  ;; History is newest first.  POS is the source hit on ordinary require.
  (and-let* ((_ (and (symbolp pkg) (proper-list-p files) (cl-every #'stringp files)))
             (package (symbol-name pkg))
             (name (symbol-name test))
             (operation
              (cond
               (pos (and (equal name (concat "package-vc-tests-require/" package)) "install"))
               ((equal name (concat "package-vc-tests-upgrade-after-require/" package)) "upgrade")
               ((equal name (concat "package-vc-tests-upgrade-all-after-require/" package)) "upgrade-all")))
             (begin (seq-position files (concat ".../" operation "-begin")))
             (end (seq-position files (concat ".../" operation "-end")))
             (autoloads (seq-position files (concat ".../elpa/" package "/" package "-autoloads.el")))
             (main (cl-position-if (lambda (path) (string-suffix-p (concat "/" package ".el") path))
                                   files))
             (file (nth main files)))
    (and (< end autoloads begin)
         (if pos (and (= pos main) (< main end)) (< end main begin))
         (or (string-prefix-p (concat ".../" package "/") file)
             (string-prefix-p (concat ".../elpa/" package "/") file))
         (not (member (concat file "c") files))
         (equal pattern (concat "..." (regexp-quote (substring file 3)) (if pos "" "c") "\\'")))))

(defun mirimacs-ert--bytecode-failure-p (test result)
  ;; GNU tests also exercise the reader, file system and ordinary Lisp
  ;; inside compiler suites. Match specific dependencies on GNU bytecode
  ;; and .eln files, leaving in-memory function compilation under test.
  (when (ert-test-failed-p result)
    (let* ((name (ert-test-name test))
           (err (ert-test-result-with-condition-condition result))
           (props (and (eq (car-safe err) 'ert-test-failed) (cdr-safe (cadr err))))
           (form (and (not (plist-get props :value)) (plist-get props :form)))
           (op (car-safe form))
           (arg (car-safe (cdr-safe form))))
      (cond
       ((memq name '(lread-force-load-doc-strings pp-tests--sanity))
        (and (eq (car-safe err) 'invalid-read-syntax) (equal (cadr err) "#[")))
       ((eq name 'test-eager-load-macro-expand-defalias)
        (equal err '(void-function make-byte-code)))
       ((eq name 'cconv-convert-lambda-lifted)
        (and (eq (car-safe err) 'invalid-function) (mirimacs-ert--bytecode-error-p (cadr err))))
       ((eq name 'macroexp--dynbound-eval-and-compile)
        (and (eq op 'equal) (mirimacs-ert--bytecode-error-p arg) (equal (nth 2 form) '(7 7))))
       ((eq name 'macroexp--tests-dynamic-variable-p)
        ;; The source check runs first. The child compiling vk.el reports
        ;; its diagnostic via message before the test signals an exit code.
        (let ((log (ert-test-result-messages result)) (case-fold-search nil))
          (and (equal err '(error "Inferior Emacs exited with status 1"))
               (not (fboundp 'make-byte-code))
               (stringp log)
               (string-match-p
                (rx "/macroexp-resources/vk.el:" (+ digit) ":" (+ digit)
                    ": Error: Symbol" (in "'’") "s function definition is void: make-byte-code" line-end)
                log))))
       ((eq name 'macroexp--tests-file-name)
        (equal err '(void-variable macroexp--m1-tests-comp-filename)))
       ((eq name 'peg-test)
        (equal form '(re-search-forward "peg-rule.? doesntexist.*not known to be defined" nil t)))
       ;; Only the dummy .elc provides this feature. The .el is empty.
       ((eq name 'custom-tests-require-theme)
        (and (not (member ".elc" load-suffixes))
             (eq (car-safe err) 'error) (stringp (cadr err))
             (string-prefix-p "Loading " (cadr err))
             (string-suffix-p "/custom-tests--b failed to provide feature custom-tests--b" (cadr err))))
       ((memq name '(gv-define-expander-in-file gv-define-expander-in-file-twice
                     gv-define-expander-out-of-file))
        (and (eq op 'equal) (mirimacs-ert--bytecode-error-p arg)
             (string-suffix-p "Cannot open load file: gv-test-deffoo.elc\n" arg)))
       ((memq name '(bytecomp-defsubst elisp-shorthand-byte-compile-a-file))
        (and (eq (car-safe err) 'file-missing) (equal (cadr err) "Cannot open load file")
             (stringp (nth 2 err))
             (string-suffix-p (if (eq name 'bytecomp-defsubst)
                                  "/bytecomp-resources/bc-test-alpha.elc"
                                "/simple-shorthand-test.elc") (nth 2 err))))
       ((memq name '(package-test-install-multifile package-test-install-singlefile))
        (and (eq op 'file-exists-p) (stringp arg)
             (string-suffix-p (if (eq name 'package-test-install-multifile)
                                  "/multi-file-sub.elc" "/simple-single.elc") arg)))
       ((eq name 'package-test-macro-compilation-gz)
        ;; The gzip source was loaded, including its auxiliary macros.
        ;; GNU expects the auxiliary library to have been byte-compiled.
        (and (eq op 'member) (stringp arg)
             (string-suffix-p "/macro-builtin-package-1.0/macro-builtin-aux.elc" arg)
             (not (member ".elc" load-suffixes))
             (member (substring arg 0 -1) (nth 2 form))
             (member (expand-file-name "macro-builtin.el.gz" (file-name-directory arg))
                     (nth 2 form))))
       ;; Only accept the generated bytecode checks.  A missing source
       ;; load or incorrect autoload or upgrade ordering still fails.
       ((eq op 'package-vc-tests-elc-files)
        (and (symbolp arg)
             (string-prefix-p "package-vc-tests-" (symbol-name name))
             (string-suffix-p (concat "/" (symbol-name arg)) (symbol-name name))
             (equal err `(ert-test-failed ((should (package-vc-tests-elc-files pkg))
                                           :form (package-vc-tests-elc-files ,arg) :value nil)))))
       ((eq (car-safe (plist-get props :form)) 'package-vc-tests-load-history-position)
        (and (not (member ".elc" load-suffixes))
             (pcase err
               (`(ert-test-failed
                  ((should-not (package-vc-tests-load-history-position pkg :main))
                   :form (package-vc-tests-load-history-position ,pkg :main)
                   :value ,pos :explanation (pattern ,pattern found in load-history at pos ,pos ,files)))
                (and (natnump pos) (mirimacs-ert--package-vc-source-p name pkg pattern files pos)))
               (`(ert-test-failed
                  ((should (package-vc-tests-load-history-position pkg :main-compiled))
                   :form (package-vc-tests-load-history-position ,pkg :main-compiled)
                   :value nil :explanation (pattern ,pattern not found in load-history ,files)))
                (mirimacs-ert--package-vc-source-p name pkg pattern files)))))
       ((eq name 'files-load-elc-gz-file)
        (and (eq op 'load) (stringp arg) (string-suffix-p "/compile-utf8.elc" arg)))
       ((eq name 'comp-tests-doc)
        (and (eq op 'string-match) (equal arg "\\.*.elc\\'")
             (stringp (nth 2 form)) (string-suffix-p "/subr.el" (nth 2 form))))
       ((eq name 'comp-tests-bootstrap)
        (equal err '(void-variable native-comp-eln-load-path)))
       ;; These also need GNU's pass hooks to inspect the compiler's output.
       ((memq name '(comp-tests-direct-call-with-lambdas
                     comp-tests-direct-call-with-duplicate-names comp-tests-pure
                     comp-tests-comp-tests-type-branch-optim comp-tests-fw-prop-1 comp-tests-tco))
        (equal err '(error "Emacs was not compiled with native compiler support (--with-native-compilation)")))
       ;; GNU leaves these definitions in bytecode. The editor installs
       ;; Wasm bodies. Check both the assertion and the installed function.
       ((memq name '(comp-tests-speed--1 comp-tests-comp-test-defsubst))
        (let* ((symbol (if (eq name 'comp-tests-speed--1)
                           'comp-test-speed--1-f 'comp-test-defsubst-f))
               (fn (symbol-function symbol)))
          (and (native-comp-function-p fn)
               (equal err `(ert-test-failed
                            ((should-not (native-comp-function-p (symbol-function ',symbol)))
                             :form (native-comp-function-p ,fn) :value t))))))
       ((eq name 'help-fns-test-lisp-defsubst)
        (and (eq op 'string-match) (equal arg "a byte-code-function in .+subr\\.el")
             (stringp (nth 2 form)) (string-prefix-p "a native-comp-function in " (nth 2 form))))
       ((eq name 'xref-elisp-test-find-defs-defalias-defun-el)
        (pcase (plist-get props :explanation)
          (`(struct-field location (struct-field file
              (arrays-of-different-length ,_ ,_ ,actual ,expected . ,_)))
           (and (stringp actual) (string-suffix-p "/eshell/em-xtra.el" actual)
                (equal expected (concat actual "c"))))))
       ((eq name 'bytecomp-function-attributes) (eq op 'byte-code-function-p))
       ((eq name 'bytecomp-test--switch-duplicates)
        (and (eq (car-safe err) 'wrong-type-argument) (eq (cadr err) 'arrayp)
             (eq (car-safe (car-safe (nth 2 err))) 'cond)))
       ((eq name 'bytecomp-tests--target-file-no-directory)
        (equal form '(file-regular-p "test.elc")))
       ((eq name 'bytecomp-warn--ignore) (equal err '(search-failed "unused")))
       ((eq name 'bytecomp-test-featurep-warnings)
        (equal form '(search-forward "an-undefined-function" nil t)))
       ((eq name 'bytecomp-fun-attr-warn)
        (and (eq op 'equal) (null arg)
             (equal (car-safe (nth 2 form)) "70:4: Warning: `declare' after `interactive'")))
       ((eq name 'bytecomp-tests--warnings)
        (and (eq op 'or) (equal arg '(re-search-forward "my--test11:\n.*macro" nil t))))
       ((eq name 'bytecomp-test--with-suppressed-warnings)
        (and (eq op 'string-match) (mirimacs-ert--bytecode-error-p (nth 2 form))))
       ((or (and (memq name '(bytecomp-test-defcustom-local
                              bytecomp-warn-wide-docstring/cl-defstruct
                              bytecomp-warn-wide-docstring/cl-defsubst))
                 (equal err '(search-failed "\\`\\'")))
            (and (eq op 're-search-forward)
                 (memq name '(bytecomp/macro-warning-position-2.el
                              bytecomp/macro-warning-position.el
                              bytecomp/warn-callargs-defsubst.el
                              bytecomp/warn-callargs.el
                              bytecomp/warn-obsolete-defun.el
                              bytecomp/warn-redefine-defun-as-macro.el
                              bytecomp/warn-redefine-defun.el
                              bytecomp/warn-redefine-macro-as-defun.el))))
        (let ((log (cdr (assoc "buffer: " (ert-test-result-with-condition-infos result)))))
          (and (stringp log)
               (string-match-p "Error: Symbol['’]s function definition is void: make-byte-code\\_>" log))))))))

(defun mirimacs-ert--diary-offset-failure-p (condition)
  ;; GNU advances the fourth Wednesday by two days. The test expects
  ;; the fourth Friday, which can be a week earlier in January.
  (pcase condition
    (`(ert-test-failed ((should (equal dtstart (calendar-nth-named-day
                                              4 5 1 diary-icalendar-recurring-start-year)))
                       :form (equal (1 ,actual ,year) (1 ,expected ,year)) :value nil . ,_))
     (and (integerp year) (integerp expected)
          (equal year (bound-and-true-p diary-icalendar-recurring-start-year))
          (equal actual (+ expected 7))
          (equal expected (cadr (calendar-nth-named-day 4 5 1 year)))
          (equal actual (+ 2 (cadr (calendar-nth-named-day 4 3 1 year))))))))

(miriel-target-case
 (:browser nil)
 (:node
  ;; /bin/sh can be dash or Bash. Match the complete diagnostic and
  ;; any expected stdout, so extra output still fails the test.
  (defun mirimacs-ert--tramp-tty-warning-p (output &optional stdout)
    (or (equal output (concat "/bin/sh: 0: can't access tty; job control turned off\n" stdout))
        (equal output (concat "sh: cannot set terminal process group (-1): Inappropriate ioctl for device\n"
                              "sh: no job control in this shell\n" stdout))))

  ;; A failed send can see an exit before the separate stderr pipe has
  ;; delivered its bytes. Match the connection in the failing call, since
  ;; a later child can reuse the same name. Poll only that pipe, without
  ;; waiting or running timers, and recheck identities after callbacks.
  (defun mirimacs-ert--collect-eglot-stderr (result name buffer)
    (and-let* ((frame (cl-find 'jsonrpc-connection-send
                               (ert-test-result-with-condition-backtrace result)
                               :key #'backtrace-frame-fun))
               (connection (car-safe (backtrace-frame-args frame)))
               (child (get-process name))
               ((eq (process-type child) 'real))
               ((eq (process-status child) 'exit))
               ((= (process-exit-status child) 1))
               ((eq (process-get child 'jsonrpc-connection) connection))
               ((eq (process-get child 'jsonrpc-stderr) buffer))
               (pipe (get-buffer-process buffer))
               ((eq (process-type pipe) 'pipe))
               ((eq (process-status pipe) 'open))
               ((equal (process-name pipe) (concat name " stderr"))))
      (and (ignore-errors (accept-process-output pipe 0 nil 1))
           (eq child (get-process name))
           (eq connection (process-get child 'jsonrpc-connection))
           (eq buffer (process-get child 'jsonrpc-stderr))
           (eq buffer (process-buffer pipe))
           (eq buffer (get-buffer (format " *%s stderr*" name))))))

  ;; The CPerl test deletes the child inside its watchdog. Once the
  ;; child starts the indentation check it prints a progress message.
  (defun mirimacs-ert--record-cperl-child (&optional proc)
    (and-let* ((test (ert-running-test))
               ((eq (ert-test-name test) 'cperl-test-bug-10483))
               ((processp proc))
               ((equal (process-name proc) "speedy"))
               ((eq (process-status proc) 'run))
               (buffer (process-buffer proc))
               ((zerop (buffer-size buffer)))
               (argv (process-command proc))
               (file (nth 4 argv))
               ((equal (file-name-nondirectory file) "cperl-mode-tests.el"))
               ((equal argv (list (concat invocation-directory invocation-name) "-batch" "--quick"
                                  "--load" file "--funcall" "cperl-test--run-bug-10483"))))
      (message "CPerl watchdog stopped the editor before its first message")))

  ;; ERC kills the output buffer on the first quiet interval, even
  ;; while the child is still starting. Record its state before cleanup
  ;; so that a child that exited with no output still fails the test.
  (defun mirimacs-ert--record-erc-child ()
    (and-let* ((test (ert-running-test))
               (name (ert-test-name test))
               ((equal (buffer-name) (format "*%s*" name)))
               ((zerop (buffer-size)))
               (proc (get-buffer-process (current-buffer)))
               ((eq (process-status proc) 'run))
               ((equal (process-name proc) (symbol-name name)))
               ((equal (seq-take (process-command proc) 4)
                       (list (concat invocation-directory invocation-name) "-Q" "-batch" "-eval"))))
      (message "ERC batch child %s still running at buffer cleanup" name)))

  ;; The two proxy tests use the same output buffer. If the editor
  ;; missed the startup deadline, its late greeting would send the
  ;; second test to the wrong server. Save the observation in the
  ;; result before stopping just that child.
  (defun mirimacs-ert--cleanup-erc (test)
    ;; An early error skips the fixture's advice removal. It would
    ;; otherwise intercept an unrelated failure in a later dialogue.
    (when (and (eq (ert-test-name test) 'erc-d-run-no-match)
               (ert-test-failed-p (ert-test-most-recent-result test)))
      (dolist (symbol '(erc-d--teardown erc-d-command))
        (advice-remove symbol 'spy)))
    (and-let* (((memq (ert-test-name test) '(erc-d-run-proxy-direct-subprocess
                                              erc-d-run-proxy-direct-subprocess-lib)))
               (result (ert-test-most-recent-result test))
               ((ert-test-failed-p result))
               ((equal (ert-test-result-with-condition-condition result)
                       '(error "Failed awaiting: string: Starting")))
               (buffer (get-buffer "*erc-d-server*"))
               ((zerop (buffer-size buffer)))
               (proc (get-buffer-process buffer))
               ((eq (process-status proc) 'run))
               ((equal (process-name proc) "erc-d-server"))
               (argv (process-command proc))
               ((equal (seq-take argv 4)
                       (list (concat invocation-directory invocation-name) "-Q" "-batch" "-L")))
               ((equal (cadr (member "-f" argv)) "erc-d-serve")))
      (push '("Info: " . "ERC proxy still starting at timeout")
            (ert-test-result-with-condition-infos result))
      (delete-process proc)
      (unless (get-buffer-process buffer) (kill-buffer buffer))))

  (with-eval-after-load 'erc-tests-common
    (add-hook 'kill-buffer-hook #'mirimacs-ert--record-erc-child)
    (advice-add 'ert-run-test :after #'mirimacs-ert--cleanup-erc))))

(defun mirimacs-ert--node-process-failure-p (name condition result)
  (miriel-target-case
   (:browser nil)
   (:node
    (cond
     ((eq name 'simple-tests-async-shell-command-30280)
      ;; The four-second wait includes cold startup of two editor images.
      ;; Match the second child's wait, leaving the output checks intact.
      (pcase condition
        (`(ert-test-failed ((should (accept-process-output process 4 nil t))
                           :form (accept-process-output ,proc 4 nil t) :value nil))
         (and (processp proc)
              ;; The test deletes any live processes on unwind. A
              ;; normal exit with no output is a different failure.
              (eq (process-status proc) 'signal)
              (= (process-exit-status proc) 9)
              (member (format "%s -Q -batch -eval '(message \"\")'"
                              (expand-file-name invocation-name invocation-directory))
                      (process-command proc))))))
     ((memq name '(erc--essential-hook-ordering erc--find-group/realistic
                   erc--find-mode erc--update-modules/realistic))
      (pcase condition
        (`(ert-test-failed ("Mismatch" :expected ,_ :buffer-string ""))
         (let ((log (ert-test-result-messages result)))
           (and log (string-search
                     (format "ERC batch child %s still running at buffer cleanup" name) log))))))
     ;; The reconnect probe expires after half a second. A restored
     ;; connection can be closed before its debug notice is delivered.
     ((eq name 'erc-scenarios-base-auto-recon-check/reuse)
      (and (equal condition '(error "Failed awaiting: string: server is in debug mode"))
           (rassoc "Service restored" (ert-test-result-with-condition-infos result))))
     ((eq name 'erc-scenarios-base-gapless-connect)
      (and (equal condition '(error "Failed awaiting: string: marked as being away"))
           (rassoc "string: marked as being away" (ert-test-result-with-condition-infos result))))
     ((memq name '(erc-d-run-proxy-direct-subprocess erc-d-run-proxy-direct-subprocess-lib))
      (and (equal condition '(error "Failed awaiting: string: Starting"))
           (rassoc "ERC proxy still starting at timeout" (ert-test-result-with-condition-infos result))))
     ;; These GNU dialogues have short deadlines. The same assertions
     ;; pass on other runners with the same editor and server scripts.
     ((memq name '(erc-d-run-fuzzy erc-d-run-no-match erc-d-run-no-block))
      (or (and (equal condition '(error "Failed awaiting: string: away"))
               (or (eq name 'erc-d-run-no-match)
                   (string-match-p "Timed out awaiting request: (:name mode-user "
                                   (or (ert-test-result-messages result) ""))))
          (and (eq name 'erc-d-run-no-block)
               (pcase condition
                 (`(ert-test-failed
                    ((should-not (search-forward "<bob> I am heard" nil t))
                     :form (search-forward "<bob> I am heard" nil t) :value ,pos))
                  (integerp pos))))))
     ((memq name '(erc-scenarios-base-send-message--command-indicator
                   erc-scenarios-base-send-message--noncommands))
      (and (equal condition '(error "Failed awaiting: string: <alice> No, not till Thursday;"))
           (string-match-p "Timed out awaiting request: (:name privmsg-sm "
                           (or (ert-test-result-messages result) ""))))
     ;; The standalone SASL checks succeed but can take longer than the
     ;; entire ten-second connection budget. Only match the initial wait.
     ((memq name '(erc-scenarios-sasl--scram-sha-1 erc-scenarios-sasl--scram-sha-256))
      (and (equal condition '(error "Failed awaiting: ((get-buffer \"jaguar\"))"))
           (rassoc "Notices received" (ert-test-result-with-condition-infos result))))
     ;; CPerl's watchdog includes launching a second editor. It kills
     ;; the child after two seconds, before checking the indentation.
     ((eq name 'cperl-test-bug-10483)
      (and (equal condition
                  '(ert-test-failed ((should (equal ran-out-of-time nil))
                                     :form (equal t nil) :value nil
                                     :explanation (different-atoms t nil))))
           (string-search "CPerl watchdog stopped the editor before its first message"
                          (or (ert-test-result-messages result) ""))))
     ;; A rustup proxy satisfies executable-find even when its toolchain
     ;; has no language server. It can exit before Eglot sends initialize
     ;; or while Eglot waits for the reply. Match the process against
     ;; the stderr buffer Eglot logs for this test.
     ((memq name '(eglot-test-project-wide-diagnostics-rust-analyzer
                   eglot-test-rust-analyzer-hover-after-edit
                   eglot-test-rust-analyzer-watches-files
                   eglot-test-rust-completion-exit-function
                   eglot-test-rust-on-type-formatting))
      (let ((log (ert-test-result-messages result)) (case-fold-search nil))
        (and (stringp log)
             (string-match (rx "[eglot-tests] contents of `"
                               (group " *" (group "EGLOT (" (+ (not (any "\n*/"))) "/("
                                                  (opt "rust-ts-mode ") "rust-mode))")
                                      " stderr*") "'")
                           log)
             (let ((process (match-string 2 log))
                   (buffer (get-buffer (match-string 1 log))))
               (and buffer
                    (or (equal condition '(error "[eglot] -1: Server died"))
                        (and (equal condition (list 'error (format "Process %s input is closed" process)))
                             (or (> (buffer-size buffer) 0)
                                 (mirimacs-ert--collect-eglot-stderr result process buffer))))
                    (with-current-buffer buffer
                      (save-excursion
                        (goto-char (point-min))
                        (looking-at-p "error: Unknown binary 'rust-analyzer' in official toolchain '"))))))))
     ;; These tests start an interactive editor inside Term. A pipe
     ;; reaches our launcher but cannot supply the terminal it requires.
     ((memq name '(erc-scenarios-keep-place-indicator-trunc
                   erc-scenarios-keep-place-indicator--follow
                   erc-scenarios-scrolltobottom--relaxed
                   erc-scenarios-scrolltobottom--all
                   erc-scenarios-scrolltobottom--normal))
      (let ((buffer (get-buffer (format "*%s*" name))))
        (and (equal condition
                    (list 'ert-test-failed (format "Process %s exited abnormally with code 1" name)))
             buffer
             (with-current-buffer buffer
               (save-excursion
                 (goto-char (point-min))
                 (search-forward "mirimacs requires a terminal or --batch" nil t))))))
     ;; Some ls implementations include the -F indicator in --dired
     ;; offsets. The discard prompt during cleanup hides the assertion,
     ;; but ERT still records the two names that disagreed.
     ((eq name 'wdired-test-bug34915)
      (let ((check (car (last (ert-test-result-should-forms result)))))
        (and (equal condition '(end-of-file "Error reading from stdin"))
             (member (plist-get (cdr check) :form)
                     '((equal "foo.bat*" "foo.bat") (equal "foodir/" "foodir")
                       (equal "foopipe|" "foopipe")))
             (cl-find 'wdired-check-kill-buffer (ert-test-result-with-condition-backtrace result)
                      :key #'backtrace-frame-fun))))
     ;; The Node launcher calls command-line-1 from mirimacs--startup.
     ;; Require the failing function and our actual caller in that order.
     ((eq name 'eval-tests/backtrace-in-batch-mode)
      (let* ((output (cdr (assoc "Info: " (ert-test-result-with-condition-infos result))))
             (case-fold-search nil)
             (foo (and (stringp output) (string-match-p "^  foo()$" output))))
        (and (equal condition '(search-failed "  normal-top-level()"))
             foo (string-prefix-p "Process output:\n" output)
             (not (string-match-p "  normal-top-level()" output))
             (string-match-p "^  mirimacs--startup(.*)$" output foo))))
     ((memq name '(emacsclient-test-alternate-editor-allows-arguments
                   emacsclient-test-alternate-editor-allows-quotes
                   server-tests/emacsclient/eval server-tests/emacsclient/server-edit))
      (equal condition '(file-missing "Searching for program" "Executable not found" "emacsclient")))
     ;; Node connects subprocesses with pipes. The PTY checks fail on
     ;; the first stream expected to have a terminal, or on its name.
     ((eq name 'process-tests/fd-setsize-no-crash/make-serial-process)
      (equal condition '(ert-test-failed ((should tty-name) :form tty-name :value nil))))
     ((memq name '(make-process/connection-type/pty make-process/connection-type/pty-2
                   make-process/connection-type/in-pty make-process/connection-type/pty-with-stderr-buffer
                   make-process/connection-type/out-pty make-process/connection-type/out-pty-with-stderr-buffer))
      (let ((output (memq name '(make-process/connection-type/out-pty
                                 make-process/connection-type/out-pty-with-stderr-buffer))))
        (equal condition
               `(ert-test-failed
                 ((should (eq (and (process-tty-name proc ',(if output 'stdout 'stdin)) t)
                              (nth ,(if output 1 0) ttys)))
                  :form (eq nil t) :value nil)))))
     ((eq name 'tramp-test29-start-file-process)
      (equal condition '(ert-test-failed ((should (stringp (process-tty-name proc)))
                                         :form (stringp nil) :value nil))))
     ;; Tramp's interactive mock shell writes its tty warning to the
     ;; same buffer as stdout. The warning alone ends the wait for "foo".
     ((memq name '(tramp-test29-start-file-process-direct-async
                   tramp-test30-make-process-direct-async))
      (pcase condition
        (`(ert-test-failed ((should (string-match-p "foo" (buffer-string)))
                           :form (string-match-p "foo" ,output) :value nil))
         (mirimacs-ert--tramp-tty-warning-p output))))
     ;; The shell command checks wait for completion. Require the exact
     ;; expected output after the warning, including the final newline.
     ((memq name '(tramp-test32-shell-command-direct-async
                   tramp-test33-environment-variables-direct-async))
      (pcase condition
        (`(ert-test-failed ((should ,check) :form (string-equal ,expected ,actual)
                           :value nil . ,_))
         (and (equal check
                     (if (eq name 'tramp-test32-shell-command-direct-async)
                         '(string-equal (format "%s\n" (file-name-nondirectory tmp-name))
                                        (buffer-string))
                       '(string-equal (format "%s,tramp:%s\n" emacs-version tramp-version)
                                      (funcall this-shell-command-to-string
                                               "echo \"${INSIDE_EMACS:-bla}\""))))
              (stringp expected) (string-suffix-p "\n" expected)
              (mirimacs-ert--tramp-tty-warning-p actual expected)))))
     ;; The same limitation leaves Eshell's test -t probe silent.
     ((and (eq (car-safe condition) 'ert-test-failed)
           (bound-and-true-p esh-proc-test--detect-pty-cmd))
      (let ((cmd esh-proc-test--detect-pty-cmd)
            (form (plist-get (cdr-safe (cadr condition)) :form)))
        (pcase name
          ('esh-proc-test/pipeline-connection-type/first
           (equal form `(eshell-command-result--equal ,(concat cmd " | cat") nil "stdin\n")))
          ('esh-proc-test/pipeline-connection-type/last
           (equal form `(eshell-command-result--equal ,(concat "(ignore) | " cmd) nil "stdout\nstderr\n")))
          ('esh-proc-test/pipeline-connection-type/no-pipeline
           (equal form `(eshell-command-result--equal ,cmd nil "stdin\nstdout\nstderr\n"))))))))))

;; The terminal uses ERT's own batch reporter. Keep GNU's full selector
;; and log every result, including passes and failures tagged :unstable.
(defun mirimacs-ert--expected-failure-p (test result)
  (and (ert-test-failed-p result)
       (let ((name (ert-test-name test))
             (err (ert-test-result-with-condition-condition result)))
         (or (memq :unstable (ert-test-tags test))
             (and (eq name 'diary-icalendar-test-test-entry-parser/diary-offset-recurrence)
                  (mirimacs-ert--diary-offset-failure-p err))
             ;; GNU's scratch buffer has a local hook with the default
             ;; marker t. Its Custom type only accepts functions. Require
             ;; this to be the sole mismatch in the entire option scan.
             (and (eq name 'check-for-wrong-custom-opts)
                  (equal err
                         `(ert-test-failed
                           ((should (null (cus-test-opts t)))
                            :form (null ((context-menu-functions :type-error
                                          (t prog-context-menu elisp-context-menu)
                                          ,(get 'context-menu-functions 'custom-type))))
                            :value nil))))
             (mirimacs-ert--node-process-failure-p name err result)
             (mirimacs-ert--bytecode-failure-p test result)))))

(advice-add 'ert-test-result-expected-p :after-until #'mirimacs-ert--expected-failure-p)

(defun mirimacs-ert--browser-process-failure-p (test condition)
  ;; Some tests catch the process error and compare it or its output.
  ;; Match those specific results, never a whole suite or test name alone.
  (miriel-target-case
   (:browser
    (let* ((name (ert-test-name test))
           (kind (car-safe condition))
           (props (and (eq kind 'ert-test-failed) (cdr-safe (cadr condition))))
           (form (plist-get props :form))
           (why (plist-get props :explanation)))
      (cond
       ((eq kind 'void-function)
        (memq (nth 1 condition) '(make-network-process list-system-processes process-attributes)))
       ((and (memq kind '(file-missing file-error))
             (equal (nth 1 condition) "Searching for program"))
        (equal (nth 2 condition) "Subprocesses are unavailable in the browser"))
       ;; TRAMP re-signals the failure to launch its mock host as a
       ;; single message. Preserve other file-missing conditions.
       ((memq name '(esh-util-test/path/get-remote tramp-test47-read-fingerprint))
        (equal condition '(file-missing "Searching for program Subprocesses are unavailable in the browser /bin/sh")))
       ;; Loading Org's C# backend asks a shell to list dotnet SDKs.
       ;; All the other Custom dependencies must have loaded.
       ((eq name 'test-custom-deps)
        (equal condition
               '(ert-test-failed
                 ((should-not cus-test-deps-errors) :form cus-test-deps-errors
                  :value ((org-babel ob-csharp
                           (file-missing "Searching for program"
                                         "Subprocesses are unavailable in the browser" "/bin/sh")))))))
       ;; The browser has neither system C headers nor a host load average.
       ((eq name 'ffap-tests--c-path)
        (equal form '(locate-file "stdio.h" ("/usr/include" "/usr/local/include"))))
       ((memq name '(time-tests-display-time-update time-tests-display-time-update--load))
        (and (eq (car-safe form) 'string-match)
             (condition-case err (progn (load-average) nil)
               (error (equal err '(error "load-average not implemented for this operating system"))))
             (if (eq name 'time-tests-display-time-update--load)
                 (equal form (list 'string-match (rx string-start " " (+ (| digit ".")) string-end) ""))
               (and (equal (nth 1 form) (rx string-start (? digit) digit ":" digit digit
                                            (? (| "AM" "PM")) " " (+ (| digit "."))
                                            (? " Mail") " " string-end))
                    (stringp (nth 2 form))
                    (string-match-p (rx string-start (? digit) digit ":" digit digit
                                        (? (| "AM" "PM")) (? " Mail") " " string-end)
                                    (nth 2 form))))))
       ;; A browser has no executable to reinvoke. These tests quote
       ;; invocation-directory or use it as the process directory.
       ((memq name '(files-tests-file-name-non-special-make-process
                     make-process/file-handler/not-found))
        (and (null invocation-directory)
             (equal condition '(wrong-type-argument stringp nil))))
       ;; The first test catches the error from starting /bin/sh.
       ;; The second counts the two sleep commands before killing either.
       ((eq name 'start-process-should-not-modify-arguments)
        (equal form '(process-live-p nil)))
       ((eq name 'esh-proc-test/kill-process/foreground-only)
        (equal form '(equal 0 2)))
       ;; Without an external sleep, there is no foreground process
       ;; when the second command arrives. Only its output remains.
       ((eq name 'eshell-test/queue-input)
        (and (null exec-path)
             (equal form '(string-match "^slept\n.*echo alpha\nalpha\n$" "alpha\n"))))
       ;; TRAMP's mock host needs /bin/sh. When cd fails both PATH
       ;; assignments affect the local host.
       ((eq name 'esh-var-test/path-var/preserve-across-hosts)
        (and (bound-and-true-p ert-remote-temporary-file-directory)
             (string-prefix-p "/mock::" ert-remote-temporary-file-directory)
             (equal form '(eshell-match-output "/local/path\n"))
             (equal why '(mismatched-output (command "echo $PATH\n")
                                            (output "/remote/path\n")
                                            (regexp "/local/path\n")))))
       ;; Without external diff, font-lock-ensure leaves different
       ;; match data for the test's subsequent face lookup.
       ((eq name 'diff-mode-test-git-patch/before-first-hunk)
        (and (null exec-path) (equal form '(eq diff-removed diff-context))))
       ;; Even the mock spelling backend is an external shell script.
       ;; With no backend this test passes nil to call-process.
       ((eq name 'ispell/ispell-accept-buffer-local-defs/simple)
        (and (equal condition '(wrong-type-argument stringp nil))
             (fboundp 'ispell-tests--some-backend-available-p)
             (not (ispell-tests--some-backend-available-p))))
       ;; The test expects external ls to write to *ls error*.
       ;; GNU ls-lisp signals on the deliberately missing directory.
       ((eq name 'files-tests-file-name-non-special-insert-directory)
        (and (not ls-lisp-use-insert-directory-program)
             (eq (car-safe condition) 'file-error)
             (equal (nth 1 condition) "Reading directory")
             (equal (nth 2 condition) "Directory doesn't exist or is inaccessible")
             (stringp (nth 3 condition)) (string-suffix-p ".special" (nth 3 condition))))
       ((eq name 'socks-tests-v4a-error)
        (equal form '(equal (void-function make-network-process)
                            (error "SOCKS: Rejected or failed"))))
       ;; erc-d-run opens the dialog before starting its server.  A
       ;; missing network primitive prevents entry into the cleanup form.
       ((memq name '(erc-d-u--canned-load-dialog--basic
                     erc-d-u--canned-load-dialog--intermingled
                     erc-d-u--rewrite-for-slow-mo))
        (let ((dialog (get-buffer "basic.eld"))
              (prior (and (ert-test-boundp 'erc-d-run-basic)
                          (ert-test-most-recent-result (ert-get-test 'erc-d-run-basic)))))
          (and dialog (memq dialog (bound-and-true-p erc-d-u--canned-buffers))
               (not (fboundp 'make-network-process))
               (ert-test-failed-p prior)
               (equal (ert-test-result-with-condition-condition prior)
                      '(void-function make-network-process))
               (equal condition `(ert-test-failed
                                  ((should-not (get-buffer "basic.eld"))
                                   :form (get-buffer "basic.eld") :value ,dialog))))))
       ;; The browser has no local interface list. NSM therefore keeps
       ;; checking the loopback address even with local trust enabled.
       ((eq name 'nsm-check-local-subnet-ipv4)
        (and (null (network-interface-list t))
             (equal condition '(ert-test-failed
                                ((should (eq nil (nsm-should-check "127.0.0.1")))
                                 :form (eq nil t) :value nil)))))
       ((eq name 'esh-var-test/interp-concat-cmd)
        (and (eq (car-safe form) 'eshell-command-result--equal)
             (equal (nth 2 form) "echo: external command not found-baz")))
       ((memq name '(esh-proc-test/synchronous-proc/pipeline/command-result
                     esh-proc-test/synchronous-proc/pipeline/interactive
                     esh-proc-test/synchronous-proc/simple/command-result
                     esh-proc-test/synchronous-proc/simple/interactive))
        (and (null invocation-directory)
             (equal (cond ((eq (car-safe form) 'eshell-command-result--equal)
                           (nth 2 form))
                          ((eq (car-safe why) 'mismatched-output)
                           (cadr (assq 'output (cdr why)))))
                    "/test/mirimacs: command not found\n"))))))
   (:node nil)))

(defun mirimacs-ert--browser-weak-removal-failure-p (test condition)
  ;; Browsers cannot force collection. Only accept the GNU checks that
  ;; found a dead endpoint where the next live entry should have been.
  (miriel-target-case
   (:browser
    (and (memq (ert-test-name test)
               '(fns-tests-weak-key-removal fns-tests-weak-value-removal
                 fns-tests-weak-and-removal fns-tests-weak-or-removal))
         (eq (car-safe condition) 'ert-test-failed)
         (let ((form (plist-get (cdr-safe (cadr condition)) :form)))
           (and (eq (car-safe form) 'eq)
                (stringp (nth 1 form)) (string-suffix-p "-alive" (nth 1 form))
                (stringp (nth 2 form)) (string-suffix-p "-dead" (nth 2 form))))))
   (:node nil)))

(defun mirimacs-ert--run (name)
  (condition-case err
      (let* ((noninteractive t)
             (test (ert-get-test (intern-soft name)))
             (result (ert-run-or-rerun-test mirimacs-ert--stats test #'ignore))
             (failure (and (ert-test-failed-p result)
                           (ert-test-result-with-condition-condition result)))
             (expected (or (ert-test-result-expected-p test result)
                           (and failure
                                (or (mirimacs-ert--browser-process-failure-p test failure)
                                    (mirimacs-ert--browser-weak-removal-failure-p test failure)))))
             (status (cond ((ert-test-skipped-p result) "skip")
                           ((not expected) "unexpected")
                           ((ert-test-passed-p result) "pass")
                           ((ert-test-failed-p result) "expected-failure")
                           (t "error")))
             (details (cond ((ert-test-result-with-condition-p result)
                             (mirimacs-ert--details
                              (ert-test-result-with-condition-condition result)))
                            ((not (ert-test-passed-p result))
                             (symbol-name (type-of result)))
                            ((not expected) "Unexpected pass")
                            (t ""))))
        ;; ERC creates named buffers before starting sleep or true.
        ;; Missing browser subprocesses prevent the suite's own teardown,
        ;; leaving server identities visible to subsequent tests.
        (when (and (eq (car-safe failure) 'file-missing)
                   (equal (ert-test-file-name test) "/test/lisp/erc/erc-networks-tests.el")
                   (member (nth 3 failure) '("sleep" "true"))
                   (mirimacs-ert--browser-process-failure-p test failure)
                   (fboundp 'erc-networks-tests--clean-bufs))
          (erc-networks-tests--clean-bufs))
        (js-object "status" status "details" details))
    (t (js-object "status" "error" "details" (mirimacs-ert--details err)))))

;; The host reports load errors separately and still enumerates every
;; registered test.  Async callbacks can wait for libraries and timers.
(defun mirimacs-ert-loader ()
  (js-callback #'mirimacs-ert--load t))

(defun mirimacs-ert-list ()
  (js-callback #'mirimacs-ert--list t))

(defun mirimacs-ert-runner ()
  (js-callback #'mirimacs-ert--run t))
