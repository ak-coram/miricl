;;;; Input and result semantics shared by the JavaScript and WASI terminals.
(in-package #:miriel)

(defvar *results* nil)

(defun reset-terminal-history ()
  (setq *results* (list nil nil nil)))

(defun check-input (source eof)
  ;; Like IELM, reject a second form before running the first one.
  (handler-case
      (multiple-value-bind (form offset empty) (read-elisp source)
        (declare (ignore form))
        (cond (empty :empty)
              ((< (el-skip-space source offset (length source)) (length source))
               (el-error "More than one sexp in input"))
              (t :ready)))
    (incomplete-input (c) (if eof (error c) :incomplete))))

(defun run-submission (terminal load-file evaluate publish)
  (el-run-finalizers)
  (progv (cond (terminal (mapcar #'el-intern '("*" "**" "***")))
               (load-file (mapcar #'el-intern '("load-file-name" "load-in-progress"))))
         (if load-file (list load-file t) *results*)
    (let ((value (funcall evaluate)))
      (funcall publish (print-elisp value))
      ;; Keep the actual guest objects and shift only after a successful
      ;; evaluation and print. Ordinary file loads leave history intact.
      (when terminal (setq *results* (list value (first *results*) (second *results*))))))
  (values))

(el-register "miriel-quit" '(&optional status)
  (lambda (&optional (status 0))
    (unless (typep status '(integer 0 255)) (el-wrong-type "exit-status" status))
    (miricl:exit status)))
