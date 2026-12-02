;; Queue only on one incoming edge, after computing the mask. The control
;; samples delivery at the join and the write samples it after RPLACA.
(dolist (write '(nil t) t)
  (let ((worker
          (miricl-compiler:compile-native
            `(lambda (cell take-arm arm)
               (declare (optimize (safety 1) (debug 0)))
               (unless (endp cell)
                 (let ((value (logxor 1 (car cell))) (seen nil))
                   (labels ((queue (callback mark result)
                              (funcall callback mark)
                              result))
                     (declare (notinline queue))
                     (let ((merged
                             (if take-arm
                                 (queue arm (lambda () (setq seen t)
                                              (values nil :extra nil :last))
                                        value)
                                 value)))
                       ,(when write '(rplaca cell merged))
                       (values seen nil merged)))))))))
    (dolist (take-arm '(nil t))
      (let ((cell (list 6)) (queued 0) (fired 0) (prior nil))
        (let ((result (multiple-value-list
                       (funcall worker cell take-arm
                         (lambda (mark)
                           (incf queued)
                           (miricl-threads:without-interrupts
                             (miricl-threads:interrupt-thread
                               (miricl-threads:current-thread)
                               (lambda ()
                                 (incf fired)
                                 (setq prior (car cell))
                                 (funcall mark)))))))))
          (miricl-threads:thread-yield)
          (assert (= fired queued (if take-arm 1 0)))
          (assert (equal result (list (and take-arm write) nil 7)))
          (assert (eql (car cell) (if write 7 6)))
          (assert (eql prior (and take-arm 6))))))))
