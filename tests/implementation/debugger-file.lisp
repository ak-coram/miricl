(in-package :cl-user)
(defun file-hir-debugger-helper () :done)
(defun file-hir-debugger (x)
  (declare (type fixnum x) (optimize (debug 3)))
  (symbol-macrolet ((alias x))
    (macrolet ((bump (&environment environment)
                 (list 'incf (macroexpand 'alias environment))))
      (values alias (file-hir-debugger-helper)))))
(symbol-macrolet ((alias x))
  (macrolet ((bump (&environment environment)
               (list 'incf (macroexpand 'alias environment))))
    (defun file-inherited-hir-debugger (x)
      (declare (type fixnum x) (optimize (debug 3)))
      (values alias :done))))

;; A file initializer can install an anonymous closure under a global name.
;; A breakpoint on the installed name must stop once at function entry.
(defun verify-file-breakpoint ()
  (let ((names nil))
    (miricl-debugger:set-breakpoint 'file-hir-debugger)
    (unwind-protect
         (let ((miricl-debugger:*invoke-debugger-hook*
                 (lambda (condition hook)
                   (declare (ignore hook))
                   (push (miricl-debugger:frame-name (first (miricl-debugger:frames))) names)
                   (continue condition))))
           (and (= (file-hir-debugger 41) 41)
                (equal names '(file-hir-debugger))))
      (miricl-debugger:remove-breakpoint 'file-hir-debugger))))
