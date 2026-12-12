(and
  ;; Safety is lexical. Dynamic trap bindings also reach existing workers.
  (loop for safety in '(nil 0 1 2 3)
        for form = `(lambda (x y)
                      ,@(when safety `((declare (optimize (safety ,safety)))))
                      (/ x y))
        always
        (loop for divide in (list (eval (list 'function form))
                                  (miricl-compiler::compile-hir form)
                                  (miricl-compiler:compile-native form))
              always
              (loop for one in '(1f0 1d0)
                    for maximum in (list most-positive-single-float most-positive-double-float)
                    for minimum in (list least-positive-single-float least-positive-double-float)
                    for infinity in '(#x7f800000 #x7ff0000000000000)
                    for magnitude in '(#x7fffffff #x7fffffffffffffff)
                    for zero = (- one one)
                    always
                    (flet ((result (x y)
                             (handler-case (miricl:float-bits (funcall divide x y))
                               (floating-point-overflow () :overflow)
                               (floating-point-underflow () :underflow)
                               (floating-point-invalid-operation () :invalid)
                               (division-by-zero () :zero))))
                      (and (eq (result 1 0) :zero)
                           (= (result minimum one) 1)
                           ;; Halfway between two subnormals rounds to the even one.
                           (= (result (* 3 minimum) 2) 2)
                           (= (result one zero) infinity)
                           (> (logand (result zero zero) magnitude) infinity)
                           (if (eql safety 3)
                               (and (eq (result maximum 1/2) :overflow)
                                    (eq (result minimum 2) :underflow))
                               (and (= (result maximum 1/2) infinity)
                                    (= (result minimum 2) 0))))))))
  ;; A loop can carry raw payloads across the backedge. The product must
  ;; honor its lexical policy before the next iteration or the final box.
  (loop for safety from 0 to 3
        for worker = (miricl-compiler:compile-native
                      `(lambda (seed factor count)
                         (declare (double-float seed factor) (optimize (safety ,safety)))
                         (dotimes (i count seed)
                           (setq seed (* (+ seed 0d0) factor)))))
        always
        (flet ((run (seed factor)
                 (handler-case (miricl:float-bits (funcall worker seed factor 2))
                   (floating-point-overflow () :overflow)
                   (floating-point-underflow () :underflow))))
          (if (= safety 3)
              (and (eq (run most-positive-double-float 2d0) :overflow)
                   (eq (run least-positive-double-float 0.5d0) :underflow))
              (and (= (run most-positive-double-float 2d0) #x7ff0000000000000)
                   (= (run least-positive-double-float 0.5d0) 0)))))
  ;; Calling a builtin indirectly uses the caller's policy. A Lisp callee
  ;; retains its own policy, including when a fast caller invokes it.
  (loop for compile in (list (lambda (form) (eval (list 'function form)))
                             #'miricl-compiler::compile-hir #'miricl-compiler:compile-native)
        for call = (funcall compile '(lambda (fn x y)
                                       (declare (optimize (safety 2)))
                                       (funcall fn x y)))
        for checked = (funcall compile '(lambda (x y)
                                          (declare (optimize (safety 3)))
                                          (* x y)))
        for large = most-positive-double-float
        always (and (= #x7ff0000000000000 (miricl:float-bits (funcall call #'* large 2d0)))
                    (handler-case (progn (funcall call checked large 2d0) nil)
                      (floating-point-overflow (c)
                        (and (eq (arithmetic-error-operation c) '*)
                             (equal (arithmetic-error-operands c) (list large 2d0))))))))
