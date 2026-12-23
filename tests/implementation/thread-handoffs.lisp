(js:define-import schedule-host-event ("threadCallbacks" "schedule") () :void)
(js:define-import mark-worker-finished ("threadCallbacks" "finish") () :void)
(miricl-threads:join-thread
  (miricl-threads:make-thread
    (lambda ()
      (schedule-host-event)
      (dotimes (i 1024) (miricl-threads:thread-yield))
      (mark-worker-finished))))
