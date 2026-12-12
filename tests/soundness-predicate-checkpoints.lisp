;; Observe delivery inside the native worker before its return can run another poll.
(flet ((check-worker (body value expected)
         (let ((worker (compile-native
                         `(lambda (value arm)
                            (declare (optimize (safety 3) (debug 0)))
                            (let ((delivered 0))
                              (labels ((queue (callback mark) (funcall callback mark) nil))
                                (declare (notinline queue))
                                ,body)))))
               (armed 0) (fired 0))
           (let ((results
                   (multiple-value-list
                     (funcall worker value
                       (lambda (mark)
                         (incf armed)
                         (miricl-threads:without-interrupts
                           (dotimes (index 2)
                             (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                               (lambda () (incf fired) (funcall mark))))))))))
             (miricl-threads:thread-yield)
             (miricl-threads:thread-yield)
             (and (= armed 1) (= fired 2) (equal results expected))))))
  (let ((operand '(progn
                    (queue arm (lambda () (incf delivered) (values :first :extra)))
                    value)))
    (and
      ;; A pending callback must run before the TYPEP branch observes DELIVERED.
      ;; Exercise both call arities and both scalar and bignum operands.
      (loop for (value environment selected) in
              '((1073741825 nil :yes) (18446744073709551616 (nil) :no))
            always
            (check-worker
              `(if (typep (progn (queue arm (lambda () (setq delivered :seen))) value)
                          '(signed-byte 64) ,@environment)
                   (values delivered :yes)
                   (values delivered :no))
              value (list :seen selected)))
      ;; The guard supplies an executable type fact for the discarded predicate.
      (loop for (operation count) in '((progn 0) (oddp 1) (plusp 2)) always
        (check-worker
          `(when (typep value 'fixnum)
             (,operation ,operand)
             (values delivered nil :tail))
          1073741825 (list count nil :tail)))
      ;; A pending interrupt can run inside either short arithmetic call. The
      ;; control observes the same last operand before any function application.
      (loop for (operand call input expected) in
          '((value last 5 (5 0)) (value (+ 7 11 last) 5 (23 :inside))
            (5 (funcall value 1 2 3 4 last) - (-13 :inside)))
        always (check-worker
                 `(let* ((last (progn (queue arm (lambda () (setq delivered :inside))) ,operand))
                         (result ,call))
                    (declare (ignorable last))
                    (values result delivered))
                 (if (symbolp input) (symbol-function input) input) expected))
      ;; Untyped operands exercise immediate hits and numeric fallbacks.
      ;; Each operation delivers its pending interrupts before either branch.
      (loop for (operation value count selected) in
          '((minusp -1 2 :yes) (plusp -1 2 :no) (minusp 1/2 2 :no) (plusp 1/2 2 :yes)
            (oddp -1 1 :yes) (evenp -1 1 :no))
        always (check-worker
                 `(if (,operation ,operand)
                      (values delivered :yes)
                      (values delivered :no))
                 value (list count selected))))))
