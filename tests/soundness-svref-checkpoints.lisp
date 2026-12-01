;; Queue the interrupt in the last operand. Reading a slot observes the
;; handler's mutation, while writing it commits after the handler has run.
(loop for mode in '(:control :read :write) always
  (let* ((slot (vector :old)) (seen nil) (armed 0)
         (worker (compile-native
                   `(lambda (slot arm)
                      (declare (optimize (safety 1) (debug 0)))
                      (let ((delivered 0))
                        (labels ((queue (callback mark value) (funcall callback mark) value))
                          (declare (notinline queue))
                          (let ((result
                                  ,(case mode
                                     (:read '(svref slot (queue arm (lambda () (incf delivered)) 0)))
                                     (:write '(setf (svref slot 0) (queue arm (lambda () (incf delivered)) :stored)))
                                     (:control '(queue arm (lambda () (incf delivered)) :control)))))
                            (values result delivered))))))))
    (let ((results
            (multiple-value-list
              (funcall worker slot
                (lambda (mark)
                  (incf armed)
                  (miricl-threads:without-interrupts
                    (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                      (lambda ()
                        (push (svref slot 0) seen)
                        (setf (svref slot 0) :changed)
                        (funcall mark)
                        (values :unrelated :extra)))))))))
      (miricl-threads:thread-yield)
      (assert (and (= armed 1) (equal seen '(:old))))
      (assert (equal results (case mode (:read '(:changed 1)) (:write '(:stored 1)) (:control '(:control 0)))))
      (assert (eq (svref slot 0) (if (eq mode :write) :stored :changed))))
    t))
