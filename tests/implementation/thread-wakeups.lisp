(let ((lock (miricl-threads:make-lock))
      (ready (miricl-threads:make-semaphore))
      (outer (miricl-threads:make-condition-variable))
      (inner (miricl-threads:make-condition-variable))
      (handled 0))
  ;; Acquiring LOCK after READY proves the worker has entered the wait.
  (flet ((park (condition timeout)
           (miricl-threads:with-lock-held (lock)
             (miricl-threads:signal-semaphore ready)
             (miricl-threads:condition-wait condition lock :timeout timeout))))
    (let ((worker (miricl-threads:make-thread
                    (lambda ()
                      (park outer 60)
                      ;; Replace the interrupted long deadline with a short one.
                      (not (miricl-threads:wait-on-semaphore ready :timeout 0.005))))))
      (miricl-threads:wait-on-semaphore ready)
      (miricl-threads:with-lock-held (lock)
        (miricl-threads:interrupt-thread worker
          (lambda () (when (park inner nil) (incf handled)))))
      (miricl-threads:wait-on-semaphore ready)
      ;; A late notification for OUTER must not release INNER.
      (miricl-threads:with-lock-held (lock)
        (miricl-threads:condition-notify outer))
      (miricl-threads:thread-yield)
      (miricl-threads:condition-notify inner)
      ;; Keep a peer runnable until the new timer expires.
      (loop while (miricl-threads:thread-alive-p worker)
            do (miricl-threads:thread-yield))
      (and (miricl-threads:join-thread worker) (= handled 1)))))
