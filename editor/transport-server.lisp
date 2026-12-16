;;;; Both servers use :SPAWN. The listener stays outside connection groups
;;;; even when a server is started by evaluating a form through an editor.
(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defun serve-client (client initialize)
  (let ((*thread-group* (make-thread-group)) (started nil))
    (unwind-protect
         (handler-case
             (progn (funcall initialize client) (setf started t))
           ;; Failed authentication or a failed hook belongs to this peer.
           (error () nil))
      (unless started
        (stop-thread-group *thread-group*)
        (close client :abort t)))))

(defun start-listener (socket port style dont-close announce register retire authenticate initialize)
  (let ((*thread-group* nil) (listener nil) (started nil) (pending nil)
        (lock (miricl-threads:make-lock :name "Editor logins")))
    (labels ((release (client)
               (miricl-threads:with-lock-held (lock)
                 (when (member client pending)
                   (setf pending (delete client pending))
                   t)))
             (login (client)
               (unwind-protect (funcall authenticate client)
                 (unless (release client) (error "Editor listener stopped.")))
               (funcall initialize client))
             (accept-one ()
               (let ((client (accept-connection socket :external-format nil :buffering t)))
                 (miricl-threads:with-lock-held (lock) (push client pending))
                 ;; Authentication can block. An idle client must not keep
                 ;; another one from connecting to a persistent server.
                 (if dont-close
                     (handler-case
                         (spawn (lambda () (serve-client client #'login))
                                :name "editor login")
                       (error () (release client) (close client :abort t)))
                     (serve-client client #'login))))
             (serve ()
               ;; Publish the actual handle before admitting the first peer.
               (receive)
               (unwind-protect
                    (handler-case
                        (loop for accepted = (accept-one)
                              until (and accepted (not dont-close)))
                      (miricl-net:socket-error () (return-from serve nil)))
                 ;; Stop pending logins without touching established clients.
                 (dolist (client (miricl-threads:with-lock-held (lock)
                                   (prog1 pending (setf pending nil))))
                   (close client :abort t)))
               (funcall retire socket)))
      (unwind-protect
           (progn
             (unless (eq style :spawn)
               (error "The guest editor server requires :STYLE :SPAWN."))
             (funcall announce port)
             (setq listener (spawn #'serve :name (format nil "Editor listener ~D" port)))
             (funcall register socket port listener)
             (send listener :listen)
             (setq started t)
             port)
        (unless started
          (when listener (kill-thread listener))
          (close-socket socket))))))
