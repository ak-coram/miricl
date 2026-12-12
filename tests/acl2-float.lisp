;; Use the upstream startup check, with its normal zero divisor available.
(progn
  (defparameter zero 0d0)
  (defun exit-with-build-error (message) (error "~A" message))
  (check-fp-signals)
  (values))
(let ((calls 0))
  (and (eql (df-signal? (progn (incf calls) -1.25d0) test) -1.25d0)
       (= calls 1)
       (loop for x in (list most-positive-double-float least-positive-double-float
                            most-negative-single-float least-positive-single-float)
             always (eql x (df-signal? x test)))
       (loop for x in (list (miricl:bits-float #x7fc00000 0f0)
                            (miricl:bits-float #xff800000 0f0)
                            (miricl:bits-float #x7ff0000000000000 0d0)
                            (miricl:bits-float #xfff8000000000000 0d0))
             always (handler-case (progn (df-signal? x test) nil)
                      (simple-error () t)))))
