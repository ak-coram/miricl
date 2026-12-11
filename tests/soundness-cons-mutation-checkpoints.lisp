;; Arm inside the final operand, then capture delivery before returning.
;; The PROGN control verifies that arming and returning the operand do not
;; themselves deliver interrupts before the observation. The queued callbacks
;; each observe the old slots, including the one at application entry.
(loop for (operation heldp) in '((progn nil) (rplaca nil) (rplacd nil)
                                 (rplaca t) (rplacd t)) always
  (let* ((writerp (not (eq operation 'progn)))
         (cell (cons :old-car :old-cdr))
         (replacement (cons :new nil))
         (seen nil) (armed 0)
         (worker (compile-native
                   `(lambda (writer cell replacement arm)
                      (declare (ignorable writer) (optimize (safety 1) (debug 0)))
                      (let ((delivered 0))
                        (labels ((queue (callback mark value)
                                   (funcall callback mark)
                                   value))
                          (declare (notinline queue))
                          (,@(if heldp '(funcall writer) (list operation)) cell
                            (queue arm (lambda () (incf delivered)
                                                  (values :interrupt :extra))
                                       replacement))
                          (values delivered nil :tail)))))))
    (let ((results
            (multiple-value-list
              (funcall worker (and heldp (symbol-function operation)) cell replacement
                (lambda (mark)
                  (incf armed)
                  (miricl-threads:without-interrupts
                    (dotimes (index 2)
                      (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                        (lambda ()
                          (push (list (car cell) (cdr cell)) seen)
                          (funcall mark))))))))))
      (miricl-threads:thread-yield)
      (miricl-threads:thread-yield)
      (assert (= armed 1))
      (assert (equal seen '((:old-car :old-cdr) (:old-car :old-cdr))))
      (assert (equal results (list (if writerp 2 0) nil :tail)))
      (assert (eq (car cell) (if (eq operation 'rplaca) replacement :old-car)))
      (assert (eq (cdr cell) (if (eq operation 'rplacd) replacement :old-cdr))))
    (when (and writerp (not heldp))
      (let ((checked (compile-native
                       `(lambda (cell replacement)
                          (declare (notinline ,operation)
                                   (optimize (safety 1) (debug 1)))
                          (,operation cell (values replacement :extra)))))
            (two-writes (compile-native
                          `(lambda (cell other)
                             (declare (optimize (safety 1) (debug 0)))
                             (,operation cell :committed)
                             (,operation other :unreachable))))
            (read-slot (if (eq operation 'rplaca) #'car #'cdr)))
        (let ((values (multiple-value-list (funcall checked cell cell))))
          (assert (and (eq (car values) cell) (null (cdr values)))))
        (assert (eq (funcall read-slot cell) cell))
        (assert (handler-case (progn (funcall two-writes cell nil) nil)
                  (type-error (condition)
                    (and (null (type-error-datum condition))
                         (eq (funcall read-slot cell) :committed)))))))
    t))
