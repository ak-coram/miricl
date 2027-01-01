;;;; The browser, terminal and MCP share this entry point. Source is
;;;; transferred separately from the invocation so CL history cannot retain it.
(in-package #:miriel)

(js:define-import take-source ("miriel" "source") () :string)
(js:define-import source-file ("miriel" "file") () :string)
(js:define-import publish-value ("miriel" "value") (:string) :void)
(js:define-import publish-state ("miriel" "state") (:string) :void)
(js:define-import register-lookup ("miriel" "lookup") (:value) :void)
(js:define-import register-completion ("miriel" "complete") (:value) :void)

(defun lookup-function (value)
  ;; A failed host lookup must not intern a new symbol.
  (let* ((name (js:from-js value))
         (symbol (and (stringp name) (find-symbol name *el-standard-obarray*))))
    (if (and symbol (el-function-p symbol)) (el-js-callback symbol) js:+undefined+)))

(defun complete-symbol (value)
  (let (matches)
    (el-map-completion-symbols
     (js:from-js value)
     (lambda (name symbol)
       (when (or (el-fboundp symbol) (el-default-boundp symbol))
         (push name matches))))
    (apply #'js:array (sort matches #'string<))))

(defun frame-command (operation frame source)
  (let ((site (miricl-debugger:frame-form frame))
        (locals (remove-if-not
                 (lambda (pair) (eq (symbol-package (car pair)) *el-standard-obarray*))
                 (miricl-debugger:frame-locals frame))))
    (ecase operation
      (:describe
       (values (second site) (third site)
               (mapcar (lambda (pair) (cons (el-symbol-name (car pair)) (print-elisp (cdr pair))))
                       locals)
               "elisp"))
      ((:eval :restart)
       (multiple-value-bind (form offset eof) (read-elisp source)
         (when (or eof (/= (el-skip-space source offset (length source)) (length source)))
           (el-error "Expected one Elisp form"))
         (let ((answer (eval-form form (or locals t))))
           (if (eq operation :eval)
               (list (print-elisp answer))
               (progn (el-list-length answer) answer))))))))

(defun frame-frontend (frame)
  (let ((site (miricl-debugger:frame-form frame)))
    (when (and (consp site) (eq (car site) 'el-debug-site)
               (consp (cdr site)) (stringp (second site))
               (consp (cddr site)) (stringp (third site)) (null (cdddr site)))
      #'frame-command)))

(defun initialize-session ()
  (reset-terminal-history)
  (el-initialize-process-environment)
  (el-initialize-network-processes)
  (setq *js-adapters* nil *el-stdout-newline* nil)
  (setf miricl-debugger::*frame-frontend* #'frame-frontend)
  (register-lookup (js:callback #'lookup-function))
  (register-completion (js:callback #'complete-symbol))
  (values))

(defun submit (mode dialect revision start line column step terminal eof load)
  ;; EL-HIR-UNIT sets DEBUG 3 on the user's form when stepping. Applying
  ;; it here would keep the entire frontend compilation block in HIR.
  (let* ((source (take-source))
         (file (source-file))
         (lexical (case dialect (:file (source-lexical-p source))
                              (:repl (source-lexical-p source t))
                              (otherwise dialect)))
         (miricl-compiler::*hir-request-key* (vector))
         (*el-loading* (if load (cons file *el-loading*) *el-loading*)))
    (when (or (not terminal)
              (ecase (check-input source eof)
                (:empty (publish-state "empty") nil)
                (:incomplete (publish-state "incomplete") nil)
                (:ready t)))
      (unwind-protect
           (progn
             (when step (miricl-debugger:set-breakpoint 'submission))
             (restart-case
                 (run-submission
                  terminal (and load file)
                  (lambda ()
                    (flet ((evaluate ()
                             (eval-source source :mode mode :file file :lexical lexical
                                          :start start :line line :column column
                                          :revision revision :debug step)))
                      (if (or load (not (member file '("<repl>" "repl.el") :test #'equal)))
                          (el-call-with-file-shorthands source #'evaluate)
                          (evaluate))))
                  #'publish-value)
               (abort () :report "Return to the Elisp REPL." (publish-state "aborted"))))
        (when step (miricl-debugger:remove-breakpoint 'submission)))))
  (values))
