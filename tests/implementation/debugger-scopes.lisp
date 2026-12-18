;; The same form sees the current cell, including after a macro-only scope
;; change, a shadowing LET and a return to the original environment.
(let* ((function
         (miricl-compiler:compile-hir
           '(lambda (x)
              (declare (optimize (debug 3)))
              (symbol-macrolet ((alias x))
                (values (identity x)
                        (progn (incf x) (identity x))
                        (symbol-macrolet ((alias (+ 10 x))) (identity x))
                        (let ((x 900)) (identity x))
                        (identity x))))
           :name 'scope-debug))
       (loaded (miricl-compiler:load-hir-code (miricl-compiler::compiler-primitive 43 function))))
  (every (lambda (run)
           (let* ((seen nil)
                  (miricl-debugger:*step-hook*
                    (lambda (frame)
                      (when (equal (miricl-debugger:frame-form frame) '(identity x))
                        (push (miricl-debugger:eval-in-frame 'alias frame) seen)))))
             (and (equal (multiple-value-list (funcall run 40)) '(40 41 41 900 41))
                  (equal (reverse seen) '(40 41 51 900 41)))))
         (list function loaded)))
