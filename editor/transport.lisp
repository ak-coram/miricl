;;;; One full-duplex byte stream per client. READ-SEQUENCE waits for exactly
;;;; the requested range unless the peer closes. Writes finish as part of the
;;;; operation, so Gray's FINISH-OUTPUT and FORCE-OUTPUT defaults are enough.
(in-package #:miricl-editor)

(defvar *transport-installed* nil)
(unless *transport-installed*
  (defun deadline (timeout)
    "Convert a timeout in seconds to an internal deadline. T means now and NIL allows an indefinite wait."
    (cond ((null timeout) nil)
          ((eq timeout t) (get-internal-real-time))
          (t (check-type timeout (real 0 *))
             (+ (get-internal-real-time) (* timeout internal-time-units-per-second)))))

  (defun seconds-remaining (deadline)
    "Return the nonnegative seconds left until DEADLINE, or NIL for an indefinite wait."
    (when deadline (max 0 (/ (- deadline (get-internal-real-time)) internal-time-units-per-second))))

  (defclass socket-stream (miricl-gray:fundamental-binary-input-stream
                           miricl-gray:fundamental-binary-output-stream)
    ((client :initarg :client :accessor client)
     (timeout :initform nil :accessor stream-timeout)
     (writer :initform (miricl-threads:make-lock :name "Editor packet writer")
             :reader stream-writer)))

  (defun make-listener (host port)
    "Listen for editor connections on the loopback interface at PORT."
    (unless (member host '("127.0.0.1" "localhost") :test #'equal)
      (error "Only a loopback editor server is supported. Got ~S." host))
    (miricl-net:listen-loopback port))

  (defun accept-client (listener timeout)
    "Accept a client and return a binary stream, or NIL if the wait times out."
    (let ((client (miricl-net:accept listener :timeout timeout)) (stream nil))
      (when client
        (unwind-protect
             (setf stream (make-instance 'socket-stream :client client))
          (unless stream (miricl-net:close-socket client))))))

  (defun set-timeout (stream timeout)
    "Set the timeout for socket reads and writes in seconds. Use NIL to wait indefinitely."
    (check-type timeout (or null (real 0 *)))
    (setf (stream-timeout stream) timeout))

  (defmethod stream-element-type ((stream socket-stream))
    '(unsigned-byte 8))

  (defmethod close ((stream socket-stream) &key abort)
    (miricl-threads:without-interrupts
      (let ((client (client stream)))
        (when client
          (setf (client stream) nil)
          (miricl-net:close-socket client :abort abort))))
    t)

  (defun ready-p (stream)
    "Test whether STREAM has input ready or its socket has closed."
    (if (typep stream 'socket-stream)
        (let ((client (client stream))) (or (not client) (miricl-net:ready-p client)))
        (listen stream)))

  (defmethod miricl-gray:stream-listen ((stream socket-stream))
    (ready-p stream))

  (defmethod miricl-gray:stream-read-sequence ((stream socket-stream) sequence start end &key)
    (if (typep sequence '(simple-array (unsigned-byte 8) (*)))
        (let ((deadline (deadline (stream-timeout stream))))
          (loop while (< start end) do
            (let ((count (miricl-net:read-octets (client stream) sequence start end
                                                  :timeout (seconds-remaining deadline))))
              (unless count (error "Editor input timed out."))
              (when (zerop count) (return))
              (incf start count)))
          start)
        (call-next-method)))

  (defmethod miricl-gray:stream-read-byte ((stream socket-stream))
    (let ((byte (make-array 1 :element-type '(unsigned-byte 8))))
      (if (zerop (read-sequence byte stream)) :eof (aref byte 0))))

  (defmethod miricl-gray:stream-write-sequence ((stream socket-stream) sequence start end &key)
    (if (typep sequence '(simple-array (unsigned-byte 8) (*)))
        (let ((deadline (deadline (stream-timeout stream))))
          ;; The lock belongs exclusively to this socket. A blocked peer
          ;; holds no mailbox or server lock, and the reader can still run.
          (miricl-threads:with-lock-held ((stream-writer stream))
            (loop while (< start end) do
              (let ((count (miricl-net:write-octets (client stream) sequence start end
                                                     :timeout (seconds-remaining deadline))))
                (unless (and count (plusp count)) (error "Editor output failed or timed out."))
                (incf start count))))
          sequence)
        (call-next-method)))

  (defmethod miricl-gray:stream-write-byte ((stream socket-stream) byte)
    (write-sequence (make-array 1 :element-type '(unsigned-byte 8) :initial-element byte) stream)
    byte)

  (defun write-packet (stream bytes)
    "Write one length-prefixed editor packet and flush STREAM."
    (let ((length (length bytes)))
      (unless (<= 1 length +packet-limit+) (error "Invalid outgoing editor packet length ~D." length))
      ;; A complete packet enters the stream as one WRITE-SEQUENCE operation.
      (let ((packet (make-array (+ length 6) :element-type '(unsigned-byte 8))))
        (loop for i below 6 for shift from -20 to 0 by 4 do
          (setf (aref packet i) (char-code (digit-char (logand #xf (ash length shift)) 16))))
        (replace packet bytes :start1 6)
        (write-sequence packet stream)
        (finish-output stream))))
  (setf *transport-installed* t))
