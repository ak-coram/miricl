;; Exercise an isolated inbox before any frames or background port
;; processes can consume the input or wake the scheduler.
(let ((port (allocate-instance (find-class 'mcclim-browser:browser-port)))
      (calls 0))
  (shared-initialize port t)
  (assert (equal '(nil :timeout)
                 (multiple-value-list (clim:process-next-event port :timeout 0))))
  (assert (equal '(nil :wait-function)
                 (multiple-value-list
                   (clim:process-next-event port :wait-function (lambda () (= (incf calls) 2))))))
  (js:invoke (js:global) "setTimeout"
    (js:callback
      (lambda ()
        (mcclim-browser::enqueue-browser-event port '(:configure :window 1))
        (mcclim-browser::enqueue-browser-event port '(:configure :window 2))))
    0)
  (mcclim-browser::wait-for-browser-event port nil nil)
  (assert (equal '(:configure :window 2) (mcclim-browser::next-browser-event port)))
  (assert (null (mcclim-browser::next-browser-event port)))
  (assert (equal '(nil :timeout)
                 (multiple-value-list (clim:process-next-event port :timeout 1/1000)))))
(values)
