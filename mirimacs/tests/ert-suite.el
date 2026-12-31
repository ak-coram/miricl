;;; Whole-file GNU ERT driver for one restored editor.  -*- lexical-binding: t; -*-

;; Tests can find fixtures relative to either a source or a library.
;; Resolve both to the same mounted test tree.  Normalize before changing
;; the prefix so ../lisp and ../etc still refer to the private installation.
(defconst mirimacs-ert--test-root "/test")
(defconst mirimacs-ert--installed-tests
  (concat "\\`" (regexp-quote (expand-file-name "../test" data-directory)) "\\(/\\|\\'\\)"))

(defun mirimacs-ert--expand-test-file (operation name directory)
  (let ((inhibit-file-name-handlers
         (cons 'mirimacs-ert--expand-test-file
               (and (eq inhibit-file-name-operation operation)
                    inhibit-file-name-handlers)))
        (inhibit-file-name-operation operation)
        (case-fold-search nil))
    (replace-regexp-in-string mirimacs-ert--installed-tests
                              (concat mirimacs-ert--test-root "\\1")
                              (expand-file-name name directory) t)))

(put 'mirimacs-ert--expand-test-file 'operations '(expand-file-name))
(add-to-list 'file-name-handler-alist
             (cons mirimacs-ert--installed-tests #'mirimacs-ert--expand-test-file))

(defun mirimacs-ert--setup ()
  ;; Match test/Makefile.in.  Restoring the editor resets its environment.
  (setq noninteractive t
        mirimacs--batch-output t
        default-directory (file-name-as-directory mirimacs-ert--test-root)
        source-directory "/")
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
  ;; Use mapatoms because apropos-internal isn't available in mirimacs.
  ;; A failed load can register tests without updating load-history.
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

(defun mirimacs-ert--run (name)
  (condition-case err
      (let* ((noninteractive t)
             (test (ert-get-test (intern-soft name)))
             (result (ert-run-or-rerun-test mirimacs-ert--stats test #'ignore))
             (expected (ert-test-result-expected-p test result))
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
