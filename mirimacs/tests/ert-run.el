;;; Run registered tests with GNU ERT.  -*- lexical-binding: t; -*-

(require 'ert)

(defun mirimacs-ert-run-test (name)
  (let* ((noninteractive t)
         (test (ert-get-test (intern name)))
         (result (ert-run-test test)))
    (unless (ert-test-passed-p result)
      (error "ERT %s failed: %S" (ert-test-name test)
             (if (ert-test-result-with-condition-p result)
                 (ert-test-result-with-condition-condition result)
               (type-of result))))
    (symbol-name (ert-test-name test))))

(defun mirimacs-ert-runner ()
  ;; Tests can suspend while waiting for a timer or loading a library.
  (js-callback #'mirimacs-ert-run-test t))
