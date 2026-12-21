;; Keep both lambda expressions so we can compile the same code again.
(let ((square-source '(lambda (x)
                        (declare (optimize (debug 2)))
                        (* x x)))
      (sum-source '(lambda (x y)
                     (declare (optimize (debug 1)))
                     (+ (* x x) (* y y)))))
  ;; Start with interpreted functions. Inspect their code and packed size.
  (let ((miricl-compiler:*compile-evaluations* nil))
    (setf (symbol-function 'square) (eval square-source)
          (symbol-function 'sum-of-squares) (eval sum-source)))
  (disassemble 'square)
  (disassemble 'sum-of-squares)

  (format t "First compilation:~%")
  (time (compile 'square square-source))
  (format t "Second compilation:~%")
  (time (compile 'sum-of-squares sum-source))

  ;; With the native compiler, DEBUG 2 retains the Wasm listing for SQUARE.
  ;; DEBUG 1 is the default. Native module sizes include their imports.
  (disassemble 'square)
  (disassemble 'sum-of-squares)
  (values (square 12) (sum-of-squares 3 4)))
