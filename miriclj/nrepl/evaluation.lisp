;;;; Report the condition in the dynamic context where it was signaled.
;;;; Completing the report after unwind discards speculative diagnostics.
(in-package #:miriclj.nrepl)

(defun attempt (function on-error)
  (let ((failed nil) (report nil))
    (handler-case
        (handler-bind ((error (lambda (condition)
                                (setf failed condition report
                                      (ignore-errors
                                        (miricl-debugger:condition-diagnostic condition :provisional t))))))
          (funcall function))
      (error (condition)
        (funcall on-error condition
                 (and report (eq failed condition)
                      (ignore-errors (miricl-debugger:complete-diagnostic report condition))))))))

(defun exception-name (condition)
  (or (miriclj::language-class-name (miriclj::language-class condition))
      (princ-to-string (type-of condition))))

(defun root-cause (condition)
  (loop repeat 32
        while (and (typep condition 'miriclj:clj-error) (miriclj:clj-error-cause condition))
        do (setf condition (miriclj:clj-error-cause condition)))
  condition)

(defun report-error (request condition diagnostic)
  (miriclj::set-bound-var (dynamic-var "*e") condition)
  (setf (session-diagnostic (request-session request)) (cons condition diagnostic))
  (let ((hook (or *caught-function* (miriclj::read-var "nrepl.middleware.caught/*caught-fn*")))
        (message (dict "status" '("eval-error") "ex" (exception-name condition)
                       "root-ex" (exception-name (root-cause condition)))))
    (if hook
        (miriclj::invoke-value-1 hook condition)
        (write-line (if diagnostic (miricl-debugger:format-diagnostic diagnostic)
                        (princ-to-string condition)) *error-output*))
    (flush-output)
    (if (field request "nrepl.middleware.caught/print?")
        (let ((key "nrepl.middleware.caught/throwable"))
          (setf (gethash key message) condition)
          (print-response request message key))
        (reply request message))))

(defun report-value (request value load-p)
  (when (query-flag (field request "inspect"))
    (return-from report-value (reply request (inspect-result request value))))
  (let* ((miriclj::*diagnostic-phase* :print-eval-result)
         (message (dict "value" value)))
    (unless load-p (setf (gethash "ns" message) miriclj::*current-namespace*))
    (print-response request message "value")))

(defun evaluate-forms (request)
  (let ((load-p (equal (field request "op") "load-file")) (last nil) (seen nil)
        (inspect-p (query-flag (field request "inspect")))
        (custom (qualified-var (field request "eval")))
        (*print-function* (request-printer request))
        (*caught-function* (resolve-hook request "nrepl.middleware.caught/caught" "nrepl.middleware.caught/error")))
    (labels ((failed (condition diagnostic)
               (report-error request condition diagnostic)
               (when (or load-p inspect-p) (return-from evaluate-forms nil)))
             (consume (form evaluate)
               (attempt
                 (lambda ()
                   (let ((value (if custom (miriclj::invoke-value-1 custom (miriclj::quoted-value form))
                                    (eval-debug-form form evaluate))))
                     (record-namespace-source form)
                     (miriclj::shift-repl-history value)
                     (flush-output)
                     (if (or load-p inspect-p) (setf last value seen t)
                         (report-value request value nil))))
                 #'failed)))
      (attempt
        (lambda ()
          (let* ((code (field request (if load-p "file" "code")))
                 (*debug-run* (unless custom (start-debug-run request code)))
                 (miriclj::*xref-hook* #'record-xref)
                 (miriclj::*code-tag-hook* (when *debug-run* #'read-debug-tag)))
            (catch (or *debug-run* '#:no-debugger)
              (miriclj:eval-source code
                :file (or (miriclj::var-value (dynamic-var "*file*")) "<repl>") :editor-file t
                :line (field request "line" 1) :column (field request "column" 1)
                :read-cond (let ((mode (field request "read-cond" "allow")))
                             (cond ((equal mode "allow") :allow) ((equal mode "preserve") :preserve)
                                   (t (miriclj::raise-clj :reader "Invalid read-cond value"))))
                :consume #'consume)
              (when seen (report-value request last load-p)))))
        #'failed))))

(defun queue-evaluation (request)
  (let ((code (field request (if (equal "eval" (field request "op")) "code" "file")))
        (ns (field request "ns")))
    (cond ((null code) (failure request "no-code"))
          ((not (stringp code)) (failure request "unknown-code-type"))
          ((and ns (not (gethash ns miriclj::*namespaces*)))
           (failure request "namespace-not-found" "ns" ns))
          (t (queue-job request (lambda (job)
                                  (with-session job (lambda ()
                                                      (evaluate-forms job)
                                                      (notify-cider-state job)))
                                  nil))))))

(register "eval" 'queue-evaluation "Read and evaluate successive Clojure forms in the live application."
          (dict "code" "Clojure source." "session" "Session to use.")
          (eval-options "id" "Request ID." "ns" "Temporary existing namespace."
                "inspect" "Inspect the result in this session."
                "enlighten" "Display expression values on the session's debugger channel."
                "eval" "Qualified function of a Clojure form."
                "file" "Source path." "file-name" "Source filename."
                "line" "Initial line." "column" "Initial column." "read-cond" "allow or preserve.")
          (dict "value" "Printed form result." "ns" "Current namespace."
                "ex" "Exception type." "root-ex" "Original exception type."))
(register "load-file" 'queue-evaluation "Evaluate the supplied file, stopping on errors."
          (dict "file" "Clojure file contents.")
          (eval-options "file-path" "Source path." "file-name" "Source filename.")
          (dict "value" "Last form result." "ex" "Exception type." "root-ex" "Original exception type."))
