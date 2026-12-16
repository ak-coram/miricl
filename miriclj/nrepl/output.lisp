;;;; A detached *out* or *err* can still be held by a future. It keeps
;;;; only the server's subscription cell, never the launching request.
(in-package #:miriclj.nrepl)

(defun unsubscribe-session (session)
  (let ((request (session-subscription session)))
    (when request
      (let ((cell (server-subscribers (owner request))))
        (setf (car cell) (remove request (car cell))
              (session-subscription session) nil))
      (ignore-errors (done request)))))

(defun unsubscribe-peer (peer)
  (dolist (request (car (server-subscribers (peer-server peer))))
    (when (eq peer (request-peer request))
      (unsubscribe-session (request-session request)))))

(defun subscribe-output (request)
  (let ((session (request-session request)))
    (miricl-threads:without-interrupts
      (cond ((not (session-retained session)) (failure request "session-ephemeral"))
            ((or (session-closed session) (peer-closed (request-peer request)))
             (failure request "unknown-session"))
            (t
             (unsubscribe-session session)
             (when (equal (field request "op") "cider/out-subscribe")
               ;; Retain only the addressing fields of this long-lived request.
               (setf (request-fields request) (if (field request "id")
                                                  (dict "id" (field request "id")) (dict))
                     (session-subscription session) request)
               (let ((cell (server-subscribers (owner request))))
                 (setf (cdr cell) (list nil))
                 (push request (car cell))))
             (if (session-subscription session)
                 (respond request "out-subscribe" (session-id session))
                 (done request)))))))

(register "cider/out-subscribe" 'subscribe-output "Stream background output until unsubscribed."
          (dict "session" "Retained session.") (dict)
          (dict "out" "Background stdout." "err" "Background stderr."))
(register "cider/out-unsubscribe" 'subscribe-output "Stop streaming background output."
          (dict "session" "Subscribed session.") (dict) (dict))
