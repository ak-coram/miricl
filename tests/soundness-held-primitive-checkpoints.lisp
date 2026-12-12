;; Arm at the last operand. The control observes how many interrupts the
;; caller delivered before the application. The held reader must see both
;; writes, including the one delivered at the application checkpoint.
(loop for call in '(nil t) always
  (let* ((items (list 21))
         (held (fdefinition (miricl-compiler::compiler-primitive 10 1 "%CONTEXT-ARGUMENT")))
         (seen nil)
         (worker (compile-native
                  `(lambda (f items arm)
                     (declare (ignorable f) (optimize (safety 1) (debug 0)))
                     (let ((delivered 0))
                       (labels ((queue (callback mark value)
                                  (funcall callback mark)
                                  value))
                         (declare (notinline queue))
                         (let ((answer (,@(if call '(funcall f) '(progn)) items
                                        (queue arm (lambda () (incf delivered) (values :extra)) 0))))
                           (values answer delivered nil :tail))))))))
    (let ((results
            (multiple-value-list
             (funcall worker held items
               (lambda (mark)
                 (miricl-threads:without-interrupts
                   (dotimes (i 2)
                     (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                       (lambda ()
                         (push (car items) seen)
                         (incf (car items))
                         (funcall mark))))))))))
      (miricl-threads:thread-yield)
      (miricl-threads:thread-yield)
      (and (equal seen '(22 21))
           (equal results (if call '(23 2 nil :tail) '(0 0 nil :tail)))))))
