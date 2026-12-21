;;;; Only an evaluation holds the current slot. The writer, control reader
;;;; and other sessions can all make progress while it waits for input.
(in-package #:miriclj.nrepl)

(defun release-job (job)
  (let ((server (owner job)) (peer (request-peer job)))
    (decf (server-count server))
    (decf (server-bytes server) (request-size job))
    (setf (peer-jobs peer) (remove job (peer-jobs peer)))))

(defun cancel-job (job &optional interrupt)
  ;; Called with scheduling deferred. Never signal an old thread by ID.
  ;; The actual job is the catch tag and each job owns its own thread.
  (unless (request-cancelled job)
    (setf (request-cancelled job) t (request-interrupt job) interrupt)
    (let ((session (request-session job)))
      (cond ((not (eq job (session-current session)))
             (setf (session-queue session) (remove job (session-queue session)))
             (release-job job)
             (done job "interrupted"))
            ((and (request-running job)
                  (not (eq (miricl-threads:current-thread) (request-thread job))))
             (miricl-threads:interrupt-thread
               (request-thread job)
               (lambda () (when (request-running job) (throw job nil)))))))))

(defun job-response (job)
  (handler-case
      (let ((response (or (funcall (request-handler job) job) (dict))))
        (setf (gethash "status" response) (append (gethash "status" response) '("done")))
        (response-bytes job response))
    (error (condition)
      (response-bytes job
        (dict "status" (list "error" (concatenate 'string (field job "op") "-error") "done")
              "message" (princ-to-string condition))))))

(defun run-job (job)
  (let ((session (request-session job)) (terminal nil))
    (unwind-protect
         (catch job
           (unwind-protect
                (when (miricl-threads:without-interrupts
                        (unless (request-cancelled job) (setf (request-running job) t)))
                  (setf terminal (job-response job)))
             (setf (request-running job) nil)))
      (miricl-threads:without-interrupts
        ;; Completion and interrupt race for this one transition. Queue both
        ;; messages before making the next job eligible for interruption.
        (release-job job)
        (unwind-protect
             (if (request-cancelled job)
                 (progn
                   (done job "interrupted")
                   (when (request-interrupt job) (done (request-interrupt job))))
                 (send-frame (request-peer job) terminal))
          (setf (session-current session) nil)
          (when (session-queue session)
            (start-job (pop (session-queue session)))))))))

(defun start-job (job)
  (setf (session-current (request-session job)) job
        (request-thread job) (miricl-threads:make-thread (lambda () (run-job job)) :name "nREPL session")))

(defun queue-job (job handler &optional query)
  (let ((server (owner job)) (session (request-session job)) (peer (request-peer job)))
    (miricl-threads:without-interrupts
      (cond ((or (peer-closed peer) (session-closed session))
             (failure job "unknown-session"))
            ((or (>= (server-count server) 128)
                 (> (+ (request-size job) (server-bytes server)) (* 4 *frame-limit*)))
             (failure job (concatenate 'string (field job "op") "-error")
                      "message" "nREPL request queue full."))
            (t
             (incf (server-count server))
             (incf (server-bytes server) (request-size job))
             (push job (peer-jobs peer))
             (setf (request-handler job) handler (request-query job) query)
             (if (session-current session)
                 (progn
                   (setf (session-queue session) (nconc (session-queue session) (list job)))
                   (when (and query (session-prompt session))
                     (miricl-threads:signal-semaphore (prompt-ready (session-prompt session)))))
                 (start-job job)))))))

(defun run-paused-query (query)
  ;; CIDER sends synchronous tooling requests from a breakpoint. Run them
  ;; on the parked worker, never the reader. Leave the request on the queue
  ;; until completion so close and disconnect can cancel it as usual.
  (let ((session (request-session query)) (terminal nil))
    (unwind-protect
         (unless (request-cancelled query) (setf terminal (job-response query)))
      (miricl-threads:without-interrupts
        (unless (request-cancelled query)
          (setf (session-queue session) (remove query (session-queue session)))
          (release-job query)
          (if terminal (send-frame (request-peer query) terminal)
              (done query "interrupted")))))))

(defun interrupt-job (request)
  (let ((session (request-session request)) (id (field request "interrupt-id")))
    (miricl-threads:without-interrupts
      (let ((current (session-current session)))
        (cond ((not (session-retained session)) (failure request "session-ephemeral"))
              ((or (null current) (request-cancelled current)) (done request "session-idle"))
              ((and id (not (equal id (field current "id"))))
               (failure request "interrupt-id-mismatch"))
              (t (cancel-job current request)))))))

(register "interrupt" 'interrupt-job "Interrupt the current request in a retained session."
          (dict "session" "Session running the request.")
          (dict "interrupt-id" "Only interrupt the request with this ID.")
          (dict "status" "interrupted, session-idle, session-ephemeral or interrupt-id-mismatch."))
