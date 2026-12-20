;; Queue the edit with scheduling disabled. The test activates the scheduler
;; only after publishing the result group that has to survive the callback.
(progn
  (defparameter *carrier-ambient-mark* nil)
  (lambda (defer cell replacement)
    (setq *carrier-ambient-mark* nil)
    (let* ((primitive (symbol-function
                        (miricl-compiler::compiler-primitive 10 1 "%%THREAD")))
           (thread (funcall primitive 0 nil nil)))
      (funcall primitive 16 nil nil)
      (funcall primitive 12 thread
               (lambda ()
                 (when cell (rplaca cell replacement))
                 (setq *carrier-ambient-mark* :ran)
                 (values :clobber :second :third)))
      (when defer (funcall primitive 12 thread (lambda ())))
      (funcall primitive 13 0 nil)
      (values))))
