(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defimplementation string-to-utf8 (string)
  (miricl-utf8:encode string))

(defimplementation utf8-to-string (octets)
  (miricl-utf8:decode octets))

(defimplementation create-socket (host port &key backlog)
  (declare (ignore backlog))
  (miricl-editor:make-listener host port))

(defimplementation local-port (socket)
  (miricl-net:local-port socket))

(defimplementation close-socket (socket)
  (miricl-net:close-socket socket))

(defimplementation accept-connection (socket &key external-format buffering timeout)
  (declare (ignore buffering))
  (when external-format (error "Editor sockets require binary streams."))
  (miricl-editor:accept-client socket timeout))

(defimplementation set-stream-timeout (stream timeout)
  (miricl-editor:set-timeout stream timeout))

(defun check-editor-interrupts ()
  #+miricl-swank-build (check-slime-interrupts)
  #+miricl-slynk-build (check-sly-interrupts))

(defimplementation wait-for-input (streams &optional timeout)
  ;; The normal :SPAWN path blocks directly in READ-SEQUENCE.
  (let ((deadline (miricl-editor:deadline timeout)))
    (loop
      (when (check-editor-interrupts) (return :interrupt))
      (let ((ready (remove-if-not #'miricl-editor:ready-p streams))
            (left (miricl-editor:seconds-remaining deadline)))
        (when (or ready (and left (zerop left))) (return ready))
        (sleep (min 1/100 (or left 1/100)))))))
