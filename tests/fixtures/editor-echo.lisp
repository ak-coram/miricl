;;;; This optional binary service knows nothing about editor protocols.
(in-package #:cl-user)
(defvar *echo-socket* nil)
(defvar *echo-thread* nil)
(defvar *echo-count* 0)
(defvar *echo-workers* nil)
(defvar *echo-cancelled* nil)

(defun echo-client (client)
  (unwind-protect
       (handler-case
           (let ((buffer (make-array 16392 :element-type '(unsigned-byte 8))))
             (loop for n = (miricl-net:read-octets client buffer 3 16388)
                   while (plusp n)
                   do (loop with end = (+ n 3) with pos = 3 while (< pos end)
                            do (incf pos (miricl-net:write-octets client buffer pos end)))))
         (miricl-net:socket-error () nil))
    (ignore-errors (miricl-net:close-socket client))))

(defun echo-accept (listener)
  (handler-case
      (loop
        (let ((socket (miricl-net:accept listener)))
          (incf *echo-count*)
          (push (miricl-threads:make-thread (lambda () (echo-client socket))
                                            :name "echo client")
                *echo-workers*)))
    (miricl-net:socket-error () nil)))

(defun echo-start (port)
  (let ((listener (miricl-net:listen-loopback port)))
    (assert (= port (miricl-net:local-port listener)))
    (assert (null (miricl-net:accept listener :timeout 0.01)))
    (assert (not (miricl-net:ready-p listener)))
    (setf *echo-socket* listener
          *echo-thread* (miricl-threads:make-thread (lambda () (echo-accept listener))
                                                     :name "echo listener"))
    :echo-ready))

;; A piped startup script can finish before the first editor connects.
(defun echo-once (port)
  (let ((listener (miricl-net:listen-loopback port)))
    (miricl-threads:make-thread
     (lambda ()
       (unwind-protect (echo-client (miricl-net:accept listener :timeout 10))
         (miricl-net:close-socket listener))))
    :echo-ready))

(defun echo-stop ()
  (miricl-net:close-socket *echo-socket*)
  (miricl-threads:join-thread *echo-thread*)
  (assert (miricl-net:close-socket *echo-socket*))
  (assert (handler-case (progn (miricl-net:local-port *echo-socket*) nil)
            (miricl-net:socket-error () t)))
  :echo-stopped)

(defun echo-denied (port)
  (handler-case
      (let ((listener (miricl-net:listen-loopback port :timeout 3)))
        (miricl-net:close-socket listener)
        :unexpected-bind)
    (miricl-net:socket-error (e) (format t "~A~%" e) :bind-failed)))

(defun echo-cancel (port)
  (let ((listener (miricl-net:listen-loopback port)))
    (unwind-protect
         (let ((thread (miricl-threads:make-thread
                         (lambda ()
                           (catch 'cancel
                             (setf *echo-cancelled* :waiting)
                             (miricl-net:accept listener))
                           (setf *echo-cancelled* :cancelled)))))
           (loop until (eq *echo-cancelled* :waiting) do (miricl-threads:thread-yield))
           (miricl-threads:interrupt-thread thread (lambda () (throw 'cancel nil)))
           (miricl-threads:join-thread thread)
           (assert (eq *echo-cancelled* :cancelled))
           (assert (null (miricl-net:accept listener :timeout 0.005))))
      (miricl-net:close-socket listener)))
  :echo-cancelled)
