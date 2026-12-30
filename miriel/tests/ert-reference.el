;;; Run matching tests with real ERT in GNU Emacs.  -*- lexical-binding: t; -*-

(require 'ert)
(let ((tests (mapcar #'intern command-line-args-left)))
  (setq command-line-args-left nil)
  (dolist (name tests)
    (unless (ert-test-boundp name) (error "Missing upstream ERT test %S" name)))
  (message "Verifying the selected ERT tests with GNU Emacs %s" emacs-version)
  (ert-run-tests-batch-and-exit (cons 'member tests)))
