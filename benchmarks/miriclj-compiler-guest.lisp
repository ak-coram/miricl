(in-package :miriclj)

(assert (eq :ready miricl-compiler::*compiler-state*))
;; Compile the timing functions together, then use the returned native entries.
(let* ((definitions (with-open-file (stream "/miriclj-compiler.lisp")
                      (loop for form = (read stream nil nil) while form
                            when (eq (car form) 'defun) collect form)))
       (entries (miricl-compiler:compile-native-module definitions)))
  (dolist (entry entries)
    (setf (symbol-function (car entry)) (cdr entry))))
(dolist (name '(benchmark-compiler-sample benchmark-read-source benchmark-lower-form
                benchmark-emit-module read-form form-payload))
  (let ((size (miricl-compiler::compiler-primitive 26 (symbol-function name))))
    (unless size (error "Expected an installed native module for ~A" name))
    (format t "~&NATIVE ~A ~D~%" name size)))
