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
                           ;; Rescaling a complex quotient must not erase a
                           ;; nonzero component before division by the scale.
                           (eql (funcall divide (complex minimum (* 3 minimum))
                                               (complex minimum minimum))
                                (complex (+ one one) one))
                           ;; Distinguish cancellation from a component that
                           ;; rounds to zero. A disabled trap keeps its sign.
                           (eql (funcall divide (complex minimum minimum)
                                               (complex one one))
                                (complex minimum zero))
                           (let ((tiny (complex (- minimum) minimum))
                                 (two (+ one one)))
                             (and (let ((miricl:*trap-floating-point-underflow* nil))
                                    (and (eql (funcall divide tiny two) (complex (- zero) zero))
                                         (eql (imagpart (funcall divide one (complex (/ maximum 8) one)))
                                              (- zero))))
                                  (if (eql safety 3)
                                      (handler-case (progn (funcall divide tiny two) nil)
                                        (floating-point-underflow (c)
                                          (and (eq (arithmetic-error-operation c) '/)
                                               (equal (arithmetic-error-operands c) (list tiny two)))))
                                      (eql (funcall divide tiny two) (complex (- zero) zero)))))
                           ;; Halfway between two subnormals rounds to the even one.
                           (= (result (* 3 minimum) 2) 2)
                           (= (result one zero) infinity)
                           (> (logand (result zero zero) magnitude) infinity)
                           (if (eql safety 3)
                               (and (eq (result maximum 1/2) :overflow)
                                    (eq (result minimum 2) :underflow))
                               (and (= (result maximum 1/2) infinity)
                                    (= (result minimum 2) 0))))))))
  ;; A reciprocal or a later step in a fold reports the source operands.
  (let ((divide (miricl-compiler:compile-native
                  '(lambda (args) (declare (optimize (safety 3))) (apply #'/ args))))
        (tiny (complex least-positive-double-float least-positive-double-float)))
    (loop for args in (list (list tiny) (list tiny 1 2))
          for type in '(floating-point-overflow floating-point-underflow)
          always (handler-case (progn (funcall divide args) nil)
                   (arithmetic-error (c)
                     (and (typep c type) (eq (arithmetic-error-operation c) '/)
                          (equal (arithmetic-error-operands c) args))))))
  ;; The quotient fits, but forming the discarded remainder overflows.
  ;; A primary-only caller may skip that product only under IEEE policy.
  (let ((ieee (miricl-compiler:compile-native
                '(lambda (x y) (values (ceiling x y)))))
        (checked (miricl-compiler:compile-native
                   '(lambda (x y)
                      (declare (optimize (safety 3)))
                      (values (ceiling x y))))))
    (loop for maximum in (list most-positive-single-float most-positive-double-float)
          for minimum in (list least-positive-single-float least-positive-double-float)
          for divisor = (* maximum 3/4)
          always
          (and (eql (funcall ieee maximum divisor) 2)
               (handler-case (progn (funcall checked maximum divisor) nil)
                 (floating-point-overflow () t))
               (let ((miricl:*trap-floating-point-overflow* nil))
                 (eql (funcall checked maximum divisor) 2))
               (handler-case (progn (funcall checked minimum 2) nil)
                 (floating-point-underflow () t)))))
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
