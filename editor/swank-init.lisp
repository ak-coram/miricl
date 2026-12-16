(in-package #:swank)

(defvar *bundle-initialized* nil)
(unless *bundle-initialized*
  (setq *global-debugger* nil
        *globally-redirect-io* nil
        *bundled-modules*
        '("SWANK-UTIL" "SWANK-REPL" "SWANK-C-P-C" "SWANK-ARGLISTS" "SWANK-FUZZY"
          "SWANK-FANCY-INSPECTOR" "SWANK-PRESENTATIONS" "SWANK-PACKAGE-FU"
          "SWANK-TRACE-DIALOG" "SWANK-MACROSTEP" "SWANK-INDENTATION"))
  (unless (subsetp *bundled-modules* *modules* :test #'string=)
    (error "Missing Swank modules ~S." (set-difference *bundled-modules* *modules* :test #'string=)))
  (let ((bundle *load-truename*))
    (setq *find-module*
          (lambda (module)
            (when (member module *bundled-modules* :test #'string-equal) bundle))))
  (before-init #.(with-open-file (in "/editor/version.txt") (read-line in)) nil)
  (init)
  (setf *bundle-initialized* t))
