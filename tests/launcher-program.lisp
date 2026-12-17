(in-package :cl-user)

(defun launcher-main ()
  (let ((args (uiop:command-line-arguments)))
    (format t "Running ~S with ~S~%" (uiop:argv0) args)
    (assert (probe-file "launcher-program.asd"))
    (cond ((equal (first args) "quit") (uiop:quit 23))
          ((equal (first args) "fail") nil)
          (t t))))
