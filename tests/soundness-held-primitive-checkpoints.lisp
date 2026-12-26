;; Arm at the last operand. The control observes how many interrupts the
;; caller delivered before the application. Both writes must precede the
;; held operation, even when it can reuse a warmed slot location.
(progn (defclass soundness-held-slot () ((payload :initform 21))) (values))
(loop for call in '(:control :context :read :write) always
  (let* ((slotp (member call '(:read :write)))
         (items (if slotp (make-instance 'soundness-held-slot) (list 21)))
         (held (case call
                 (:read #'slot-value)
                 (:write #'(setf slot-value))
                 (t (fdefinition (miricl-compiler::compiler-primitive 10 1 "%CONTEXT-ARGUMENT")))))
         (seen nil)
         (worker (compile-native
                  `(lambda (f items arm)
                     (declare (ignorable f) (optimize (safety 1) (debug 0)))
                     (let ((delivered 0))
                       (labels ((queue (callback mark value)
                                  (funcall callback mark)
                                  value))
                         (declare (notinline queue))
                         (let ((answer (,@(case call (:control '(progn)) (:write '(funcall f 99))
                                                   (t '(funcall f))) items
                                        (queue arm (lambda () (incf delivered) (values :extra))
                                               ,(if slotp ''payload 0)))))
                           (values answer delivered nil :tail))))))))
    (when slotp
      (dotimes (i 3) (funcall worker held items (lambda (mark) (declare (ignore mark)))))
      (setf (slot-value items 'payload) 21))
    (let ((results
            (multiple-value-list
             (funcall worker held items
               (lambda (mark)
                 (miricl-threads:without-interrupts
                   (dotimes (i 2)
                     (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                       (lambda ()
                         (if slotp
                             (progn (push (slot-value items 'payload) seen)
                                    (incf (slot-value items 'payload)))
                             (progn (push (car items) seen) (incf (car items))))
                         (funcall mark))))))))))
      (miricl-threads:thread-yield)
      (miricl-threads:thread-yield)
      (and (equal seen '(22 21))
           (equal results (case call
                            (:control '(0 0 nil :tail))
                            (:write '(99 2 nil :tail))
                            (t '(23 2 nil :tail))))
           (or (not slotp) (= (slot-value items 'payload) (if (eq call :write) 99 23)))))))
