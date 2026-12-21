;;;; One reader and one serial writer per peer. Never hold a session lock
;;;; while the socket or the Clojure evaluator waits.
(in-package #:miriclj.nrepl)

(defun close-session (request)
  (let ((session (request-session request)))
    (miricl-threads:without-interrupts
      (setf (session-closed session) t)
      (drop-debugger session)
      (unsubscribe-session session)
      (drop-trace-subscriptions nil session)
      (remhash (session-id session) (server-sessions (owner request)))
      (when (session-current session) (cancel-job (session-current session)))
      (mapc #'cancel-job (session-queue session)))
    (done request "session-closed")))

(register "close" 'close-session "Retire a session."
          (dict "session" "Session to close.") (dict)
          (dict "status" "session-closed on success."))

(defun disconnect (peer)
  (miricl-threads:without-interrupts
    (unless (peer-closed peer)
      (let ((server (peer-server peer)))
        (setf (peer-closed peer) t (peer-frames peer) nil
              (server-peers server) (delete peer (server-peers server)))
        (loop for session being the hash-values of (server-sessions server)
              when (debug-channel session peer) do (drop-debugger session)))
      (unsubscribe-peer peer)
      (drop-trace-subscriptions peer nil)
      (miricl-net:close-socket (peer-socket peer) :abort t)
      (mapc #'cancel-job (peer-jobs peer))
      (miricl-threads:signal-semaphore (peer-ready peer)))))

(defun write-responses (peer)
  (unwind-protect
       (handler-case
           (loop
             (miricl-threads:wait-on-semaphore (peer-ready peer))
             (let ((bytes (miricl-threads:without-interrupts
                            (unless (peer-closed peer)
                              (let ((frame (pop (peer-frames peer))))
                                (decf (peer-bytes peer) (length frame))
                                frame)))))
               (unless bytes (return))
               (loop with pos = 0 while (< pos (length bytes))
                     do (incf pos (miricl-net:write-octets (peer-socket peer) bytes pos (length bytes))))))
         (miricl-net:socket-error () nil))
    (disconnect peer)))

(defun read-requests (peer)
  (let ((next (message-reader
               (lambda (buffer)
                 (miricl-net:read-octets (peer-socket peer) buffer 0 (length buffer))))))
    (unwind-protect
         ;; An invalid byte stream has no safe resynchronization marker.
         ;; Retire only this transport, preserving all retained sessions.
         (handler-case (loop until (peer-closed peer) do
                         (multiple-value-bind (fields size) (funcall next)
                           (dispatch peer fields size)))
           (error () nil))
      (disconnect peer))))

(defun accept-peers (server)
  (handler-case
      (loop until (server-closed server) do
        (let ((socket (miricl-net:accept (server-listener server))))
          (miricl-threads:without-interrupts
            (if (server-closed server)
                (miricl-net:close-socket socket :abort t)
                (let ((peer (make-peer :socket socket :server server)))
                  (push peer (server-peers server))
                  (setf (peer-writer peer)
                        (miricl-threads:make-thread (lambda () (write-responses peer)) :name "nREPL writer")
                        (peer-reader peer)
                        (miricl-threads:make-thread (lambda () (read-requests peer)) :name "nREPL reader")))))))
    (miricl-net:socket-error () nil)))

(defun start-server (&rest options)
  (let ((port nil))
    (loop for tail on options by #'cddr for (key value) = tail do
      (unless (and (cdr tail) (eq key (miriclj::keyword-value "port")) (not port)
                   (typep value '(integer 0 65535)))
        (miriclj::raise-clj :argument "Use (nrepl.server/start-server :port <0..65535>)"))
      (setf port value))
    (unless port (miriclj::raise-clj :argument "nREPL requires an authorized :port"))
    (handler-case
        (let* ((server (make-server :bindings (initial-bindings)))
               (listener (miricl-net:listen-loopback port))
               (handle nil))
          (unwind-protect
               (miricl-threads:without-interrupts
                 ;; Port zero asks the host to choose a port at bind time.
                 (setf handle (miriclj::value-assoc nil (miriclj::keyword-value "port")
                                                   (miricl-net:local-port listener))
                       (server-listener server) listener
                       (server-thread server)
                       (miricl-threads:make-thread (lambda () (accept-peers server)) :name "nREPL listener")
                       (gethash handle *servers*) server)
                 handle)
            (unless (and handle (gethash handle *servers*))
              (miricl-net:close-socket listener))))
      (error (condition)
        (miriclj::raise-clj :io "Cannot start nREPL on port ~D: ~A" port condition)))))

(defun stop-server (&rest args)
  (unless (= (length args) 1) (miriclj::raise-clj :arity "stop-server takes one server"))
  (let* ((handle (car args)) (server (gethash handle *servers*)) (peers nil) (workers nil))
    (unless server (miriclj::raise-clj :argument "Expected a running nREPL server"))
    (miricl-threads:without-interrupts
      (remhash handle *servers*)
      (setf (server-closed server) t peers (copy-list (server-peers server)))
      (miricl-net:close-socket (server-listener server))
      (dolist (peer peers)
        (dolist (job (peer-jobs peer))
          (when (request-thread job) (push (request-thread job) workers))))
      (mapc #'disconnect peers)
      (clrhash (server-sessions server)))
    (miricl-threads:join-thread (server-thread server))
    (dolist (peer peers)
      (miricl-threads:join-thread (peer-reader peer))
      (miricl-threads:join-thread (peer-writer peer)))
    (dolist (worker workers)
      (unless (eq worker (miricl-threads:current-thread)) (miricl-threads:join-thread worker)))
    handle))

(unless (miriclj::find-var "nrepl.server/start-server")
  (miriclj::install-var "nrepl.server" "start-server" #'start-server)
  (miriclj::install-var "nrepl.server" "stop-server" #'stop-server))
