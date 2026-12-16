(in-package :cl-user)

(defvar *tool-observation*)
(defun browser-call-sites (name)
  (cdr (assoc :calls
              (lem-lisp-mode/internal::lisp-eval
               `(micros:xrefs '(:calls :macroexpands :binds :references :sets :specializes) ,name)))))

(defun check-editor-tools ()
  (setf *tool-observation*
        (handler-case
            (let* ((name "browser-compiled-check")
                   (definitions (lem-lisp-mode/internal::find-definitions-by-name name))
                   (uses (browser-call-sites name))
                   (documentation (lem-lisp-mode/internal::lisp-eval
                                   `(micros/lsp-api:hover-symbol ,name)))
                   (items (lem-lisp-mode/completion:eval-completions
                           "browser-compiled-che" "CL-USER")))
              (list (length definitions)
                    (length uses)
                    (and (search "Sample function" documentation) t)
                    (and (find name items :key #'first :test #'string-equal) t)))
          (error (condition) (princ-to-string condition)))))

(defun check-stale-definition ()
  (lem:insert-string (lem:current-point) " ")
  (setf *tool-observation*
        (and (null (lem-lisp-mode/internal::find-definitions-by-name "browser-compiled-check"))
             (null (browser-call-sites "browser-compiled-check")))))

(defun check-inspector-recovery ()
  ;; Select the rendered value by its button, independent of the order
  ;; in which Micros assigns indexes to the title and parts.
  (lem:switch-to-window (lem:pop-to-buffer (lem:get-buffer "*lisp-inspector*")))
  (lem:move-to-position (lem:current-point) (1+ (search "12345" (lem:buffer-text (lem:current-buffer)))))
  (let ((index (lem-lisp-mode/inspector::inspector-get-part)))
    (setf *tool-observation* nil)
    (lem-lisp-mode/connection:remote-eval
     (lem-lisp-mode/connection:current-connection) '(micros:inspect-nth-part 999999)
     :continuation (lambda (answer)
                     (setf *tool-observation* (eq :abort (first answer)))))
    (funcall (lem-lisp-mode/inspector::make-inspect-action :part index))))
(values)
