(in-package #:swank)

;; Stock SLDB also sends the echo area's line and column counts for d.
;; Swank's pretty-printer takes only the expression, frame and package.
;; Adapt only that literal request and let Swank route it as usual.
(defun normalize-sldb-pprint-request (connection event)
  (declare (ignore connection))
  (match event
    ((:emacs-rex ('pprint-eval-string-in-frame text frame package lines width) _ thread _)
     (when (and (integerp thread) (stringp text) (integerp frame) (stringp package)
                (integerp lines) (integerp width))
       (setf (second event) (list 'pprint-eval-string-in-frame text frame package))))
    (_ nil))
  nil)

;; Swank initializes this list on every load, including a bundle reload.
(add-hook *event-hook* 'normalize-sldb-pprint-request)

(defvar *bundle-initialized* nil)
(unless *bundle-initialized*
  (setq *global-debugger* nil
        *globally-redirect-io* nil
        *enable-event-history* nil
        *macroexpand-printer-bindings*
        (substitute '(*print-circle* . t) '*print-circle* *macroexpand-printer-bindings* :key #'car)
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
