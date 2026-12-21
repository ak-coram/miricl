;;;; Cooperative byte streams for explicitly authorized loopback ports.
(in-package #:miricl-net)

(define-condition socket-error (simple-error) ())
(setf (documentation 'socket-error 'type)
      "A loopback socket operation failed, was denied or is unavailable on this host.")

;; Capabilities are recognized by identity. A copied structure, printed
;; handle or old generation cannot resolve to a newly opened connection.
(defstruct (socket (:constructor %socket ())))
(defvar *open* (make-hash-table :test 'eq))

(defun %fail (reason)
  (error 'socket-error :format-control reason))

(defun %check (result)
  (if (minusp result)
      (%fail (case result
               (-2 "The host has no asynchronous loopback service.")
               (-3 "Closed or invalid loopback socket.")
               (-4 "Loopback port not authorized or permission denied.")
               (-6 "Loopback socket limit exceeded.")
               (otherwise "Loopback bind or transport failed.")))
      result))

(defun %id (socket role)
  (let ((entry (gethash socket *open*)))
    (unless (and entry (or (null role) (eq role (car entry)))) (%check -3))
    (cdr entry)))

(defun %timeout (seconds)
  (when seconds (check-type seconds (real 0 *)))
  seconds)

(defun %call (operation handle &optional timeout)
  (%check (miricl::%%loopback operation handle nil 0 0 timeout)))

(defun %adopt (role handle)
  (let ((socket (%socket)))
    (setf (gethash socket *open*) (cons role handle))
    socket))

(defun listen-loopback (port &key (timeout 10))
  "Open a listener on an authorized IPv4 loopback PORT. Use zero to request a free port."
  (check-type port (integer 0 65535))
  (%timeout timeout)
  (miricl-threads::%critical
    (let ((id (%call 1 port)) (installed nil))
      (unwind-protect
           (let ((bound (%call 2 id timeout)))
             (when (zerop bound) (%fail "Loopback listen timed out."))
             (unless (if (zerop port) (<= 1 bound 65535) (= bound port))
               (%fail "Invalid loopback bound port."))
             (setq installed (%adopt :listener id)))
        (unless installed (miricl::%%loopback 7 id nil 0 0 nil))))))

(defun local-port (listener)
  "Return the loopback port bound to LISTENER."
  (let ((port (%call 2 (%id listener :listener) 0)))
    (unless (zerop port) port)))

(defun accept (listener &key timeout)
  "Wait for a connection and return its socket, or NIL on timeout."
  (%timeout timeout)
  (miricl-threads::%critical
    (let ((id (%call 3 (%id listener :listener) timeout)))
      (unless (zerop id) (%adopt :stream id)))))

(defun %transfer (op socket data start end timeout)
  (check-type data (simple-array (unsigned-byte 8) (*)))
  (check-type start (integer 0 *))
  (check-type end (integer 0 *))
  (unless (<= start end (length data)) (%fail "Invalid loopback octet range."))
  (%timeout timeout)
  (let ((id (%id socket :stream)) (size (min 16384 (- end start))))
    (when (zerop size) (return-from %transfer 0))
    ;; A blocked writer owns its input across callbacks and suspension.
    (when (= op 5)
      (setq data (subseq data start (+ start size)) start 0))
    (let ((result (miricl::%%loopback op id data start size timeout)))
      (cond ((zerop result) nil)
            ((and (= op 4) (= result -1)) 0)
            (t (%check result))))))

(defun read-octets (socket data start end &key timeout)
  "Read into DATA from START up to END. Return the byte count, zero at EOF or NIL on timeout."
  (%transfer 4 socket data start end timeout))

(defun write-octets (socket data start end &key timeout)
  "Write bytes of DATA from START up to END. Return the number accepted or NIL on timeout."
  (%transfer 5 socket data start end timeout))

(defun ready-p (socket &key write)
  "Test whether SOCKET is ready for reading or accepting, or for writing if WRITE is true."
  (plusp (%check (miricl::%%loopback 6 (%id socket nil) nil 0 (if write 2 5) nil))))

(defun close-socket (socket &key abort)
  "Close SOCKET. Wait for pending output on a stream unless ABORT is true."
  (check-type socket socket)
  (miricl-threads::%critical
    (let ((entry (gethash socket *open*)))
      (when entry
        (remhash socket *open*)
        (unwind-protect
             (when (and (not abort) (eq (car entry) :stream))
               (when (zerop (%call 8 (cdr entry) 1)) (%fail "Loopback write timed out.")))
          (miricl::%%loopback 7 (cdr entry) nil 0 0 nil)))))
  t)

(defun https-get (url file)
  "Download an HTTPS response to FILE. Signal FILE-ERROR on failure."
  (check-type url string)
  (when (wild-pathname-p file) (error 'file-error :pathname file))
  (miricl::%%filesystem 8 (miricl::%source-path file) url)
  (probe-file file))
