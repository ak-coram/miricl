;; Queue immediately before the bitwise observation. The control confirms
;; argument setup/return alone does not service the interrupt.
(loop for (expression expected) in '((x 6) ((logand x y) 4) ((logior x y) 7)
                                      ((logbitp y x) nil) ((if (logtest x y) t nil) t)
                                      ((logxor x y) 3) ((logxor x 0) 6)
                                      ((progn (logior x y) :done) :done)
                                      ((logand source 255) 6))
      always
      (loop for safety in '(0 1) always
        (let ((worker (compile-native
                        `(lambda (x y array arm)
                           (declare (optimize (safety ,safety) (debug 0)))
                           (when (and (typep x 'fixnum) (typep y 'fixnum))
                             (let ((delivered nil) (source (aref array 0)))
                               (declare (ignorable source))
                               (labels ((queue (callback mark) (funcall callback mark) nil))
                                 (declare (notinline queue))
                                 (queue arm (lambda () (setq delivered t)))
                                 (let ((result ,expression))
                                   (values result delivered))))))))
              (armed 0) (fired 0))
          (let ((result
                  (multiple-value-list
                    (funcall worker 6 5 (make-array 1 :element-type 'fixnum :initial-element 6)
                      (lambda (mark)
                        (incf armed)
                        (miricl-threads:without-interrupts
                          (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                            (lambda () (incf fired) (funcall mark)))))))))
            (miricl-threads:thread-yield)
            (and (= armed fired 1)
                 (equal result (list expected (not (eq expression 'x)))))))))
