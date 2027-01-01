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
  (load file nil t t))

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
       ((memq name '(comp-tests-direct-call-with-lambdas
                     comp-tests-direct-call-with-duplicate-names comp-tests-pure))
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

;; The terminal uses ERT's own batch reporter. Both runners consult this
;; predicate after GNU's expectations, including skips, have been checked.
(advice-add 'ert-test-result-expected-p :after-until #'mirimacs-ert--bytecode-failure-p)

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
