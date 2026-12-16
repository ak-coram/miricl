;;;; Slynk owns the global listener and connection lists in its sentinel.
;;;; Acknowledge registration and stop before returning to the caller, so
;;;; an immediate STOP-SERVER / CREATE-SERVER can safely reuse the port.
(in-package #:slynk)

(defvar *sentinel-lock* (miricl-threads:make-lock :name "Slynk sentinel"))

(defun send-to-sentinel (message)
  (if (and slynk-backend::*editor-thread*
           (eq slynk-backend::*editor-thread* (find-registered 'sentinel)))
      (sentinel-serve message)
      (let ((ack (unless (eq (car message) :close-connection)
                   (list (miricl-threads:make-semaphore)))))
        (miricl-threads:without-interrupts
          (miricl-threads:with-lock-held (*sentinel-lock*)
            (let ((slynk-backend::*thread-group* nil)) (start-sentinel))
            (send (find-registered 'sentinel) (cons ack message))))
        (when ack
          (unless (miricl-threads:wait-on-semaphore (car ack) :timeout 10)
            (error "Timed out waiting for the Slynk sentinel."))
          (when (cdr ack) (error (cdr ack)))))))

(defun sentinel ()
  (loop
    (destructuring-bind (ack . request) (receive)
      ;; Do not hold the queue lock during I/O or connection hooks.
      (unwind-protect
           (handler-case (sentinel-serve request)
             (error (condition)
               (if ack (setf (cdr ack) condition)
                   (log-event "Slynk sentinel: ~A~%" condition))))
        (when ack (miricl-threads:signal-semaphore (car ack)))
        ;; Closing a connection can stop the sender immediately after its
        ;; message arrives. Consult the queue itself to decide when to exit.
        (miricl-threads:with-lock-held (*sentinel-lock*)
          (when (and (null *servers*) (null *connections*)
                     (null (slynk-backend::editor-thread-messages (current-thread))))
            (register-thread 'sentinel nil)
            (return)))))))
