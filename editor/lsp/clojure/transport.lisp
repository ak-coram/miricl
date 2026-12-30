;;;; Stream peers use Content-Length framing. An in-page peer exchanges
;;;; complete JSON messages with the same dispatcher without opening a port.
(in-package #:miricl-lsp)

(defun write-all (socket bytes)
  (loop with pos = 0 while (< pos (length bytes))
        do (incf pos (or (miricl-net:write-octets socket bytes pos (length bytes) :timeout 30)
                         (error 'miricl-net:socket-error :format-control "LSP write timed out.")))))

(defun send-message (session message)
  (when (session-send session)
    (return-from send-message (js:call (session-send session)
                                      (js:invoke (js:global "JSON") "stringify" message))))
  (let* ((body (miricl-utf8:encode (js:from-js (js:invoke (js:global "JSON") "stringify" message))))
         (header (format nil "Content-Length: ~D~C~C~C~C" (length body)
                         #\Return #\Linefeed #\Return #\Linefeed))
         (socket (session-socket session)))
    (write-all socket (miricl-utf8:encode header))
    (write-all socket body)))

(defun parse-message (body)
  ;; A valid byte count lets us recover after malformed UTF-8 or JSON.
  ;; Never walk a client-selected object recursively.
  (handler-case
      (js:from-js (js:invoke (js:global "JSON") "parse" (miricl-utf8:decode body)))
    (error () :parse-error)))

(defun frame-reader (socket)
  (let ((buffer (make-array 16384 :element-type '(unsigned-byte 8))) (pos 0) (end 0))
    (lambda ()
      (let ((remaining 8192) (size nil))
        (labels ((refill ()
                   (when (= pos end)
                     (setf pos 0 end (miricl-net:read-octets socket buffer 0 (length buffer)))
                     (when (zerop end) (throw 'eof nil))))
                 (next ()
                   (when (minusp (decf remaining)) (error "Oversized LSP header."))
                   (refill)
                   (prog1 (aref buffer pos) (incf pos)))
                 (header-line ()
                   (with-output-to-string (out)
                     (loop for byte = (next) until (= byte 13) do
                       (unless (or (= byte 9) (<= 32 byte 126)) (error "Invalid LSP header."))
                       (write-char (code-char byte) out))
                     (unless (= 10 (next)) (error "Expected CRLF.")))))
          (loop for line = (header-line) until (zerop (length line)) do
            (let* ((colon (or (position #\: line) (error "Missing header separator.")))
                   (name (subseq line 0 colon))
                   (value (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))
              (cond ((string-equal name "Content-Length")
                     (unless (and (not size) (plusp (length value))
                                  (every #'digit-char-p value)
                                  (< (setf size (parse-integer value)) array-dimension-limit))
                       (error "Invalid LSP Content-Length.")))
                    ((string-equal name "Content-Type")
                     (let ((charset (search "charset=" value :test #'char-equal)))
                       (when (and charset (not (member (subseq value (+ charset 8))
                                                      '("utf-8" "utf8") :test #'string-equal)))
                         (error "LSP requires UTF-8.")))))))
          (unless size (error "Missing LSP Content-Length."))
          ;; A header alone must not allocate the declared payload.
          (let ((body (make-array (min size (length buffer)) :element-type '(unsigned-byte 8))) (index 0))
            (loop while (< index size) do
              (refill)
              (when (= index (length body))
                (setf body (adjust-array body (min size (* 2 index)))))
              (let ((n (min (- (length body) index) (- end pos))))
                (replace body buffer :start1 index :start2 pos :end2 (+ pos n))
                (incf pos n)
                (incf index n)))
            (values (parse-message body) size)))))))

;; Slow the stream reader while a backlog drains. These watermarks
;; affect scheduling only. Even a single larger message is accepted.
(defstruct inbox (ready (miricl-threads:make-semaphore)) jobs active (bytes 0)
  (space (miricl-threads:make-semaphore)) waiting closed)

(defun resume-reader (inbox)
  (when (inbox-waiting inbox)
    (setf (inbox-waiting inbox) nil)
    (miricl-threads:signal-semaphore (inbox-space inbox))))

(defun reader-ready-p (inbox)
  (loop
    (miricl-threads:without-interrupts
      (when (inbox-closed inbox) (return nil))
      (when (or (not (inbox-jobs inbox))
                (and (< (length (inbox-jobs inbox)) 128) (< (inbox-bytes inbox) 16777216)))
        (return t))
      (setf (inbox-waiting inbox) t))
    (miricl-threads:wait-on-semaphore (inbox-space inbox))))

(defun enqueue (inbox message size)
  (let* ((job (decode-job message size)) (method (job-method job))
         (notice (eq (job-id job) js:+undefined+)))
    (if (and notice (equal method "$/cancelRequest"))
        (let ((target (ignore-errors (message-id (field message "params")))))
          (when (and target (not (eq target js:+undefined+)))
            (miricl-threads:without-interrupts
              (let ((job (find target (if (inbox-active inbox)
                                          (cons (inbox-active inbox) (inbox-jobs inbox))
                                          (inbox-jobs inbox)) :key #'job-id :test #'equal)))
                (when job (setf (job-cancelled job) t))))))
        (miricl-threads:without-interrupts
          (incf (inbox-bytes inbox) size)
          (setf (inbox-jobs inbox) (nconc (inbox-jobs inbox) (list job)))
          (miricl-threads:signal-semaphore (inbox-ready inbox))))
    (and notice (equal method "exit"))))

(defun await-job (session inbox)
  ;; Drain already queued edits and queries first. A timeout runs the
  ;; oldest due publication on this dispatcher, using the current text.
  (loop for due = (and (eq (session-state session) :ready)
                       (first (session-pending-diagnostics session)))
        for timeout = (and due (max 0 (/ (- (cdr due) (get-internal-real-time))
                                        internal-time-units-per-second)))
        until (miricl-threads:wait-on-semaphore (inbox-ready inbox) :timeout timeout)
        do (let ((uri (car due)))
             (handler-case (publish session uri (gethash uri (session-documents session)))
               (miricl-net:socket-error (condition) (error condition))
               (error () (publish session uri nil))))))

(defun process-jobs (session inbox)
  (unwind-protect
       (loop
         (scan-idle session inbox)
         (await-job session inbox)
         (let ((job (miricl-threads:without-interrupts
                      (setf (inbox-active inbox) (pop (inbox-jobs inbox))))))
           (unless job (return))
           (dispatch session job)
           (miricl-threads:without-interrupts
             (decf (inbox-bytes inbox) (job-size job))
             (resume-reader inbox)
             (setf (inbox-active inbox) nil))))
    (miricl-threads:without-interrupts
      (setf (inbox-closed inbox) t)
      (resume-reader inbox))
    (when (session-socket session)
      (miricl-net:close-socket (session-socket session)))))

(defun connect (send)
  "Open an in-process session. SEND receives JSON strings. Call the returned
JavaScript function with one JSON string per message and send exit to close."
  (unless (and (js:valuep send) (equal (js:typeof send) "function"))
    (error "LSP requires a JavaScript send function."))
  (let ((session (make-session :send send))
        (inbox (make-inbox)) (closed nil))
    (miricl-threads:make-thread
     (lambda ()
       (unwind-protect (process-jobs session inbox) (setf closed t)))
     :name "LSP dispatcher")
    (js:callback
     (lambda (text)
       (when closed (error "The LSP connection is closed."))
       (unless (equal (js:typeof text) "string") (error "Expected an LSP JSON string."))
       (let ((message (handler-case (js:from-js (js:invoke (js:global "JSON") "parse" text))
                        (error () :parse-error))))
         (when (enqueue inbox message 0)
           (setf closed t)
           (miricl-threads:signal-semaphore (inbox-ready inbox))))
       js:+undefined+))))

(defun serve (socket &optional stdio)
  (let* ((session (make-session :socket socket :stdio stdio))
         (next (frame-reader socket)) (inbox (make-inbox)) (drain nil)
         (worker (miricl-threads:make-thread
                  (lambda ()
                    ;; Never enter the application's debugger on a disconnect.
                    (handler-case (process-jobs session inbox)
                      (miricl-net:socket-error () (setf (session-state session) :aborted))))
                  :name "LSP dispatcher")))
    (unwind-protect
         (progn
           (catch 'eof
             (loop while (reader-ready-p inbox) do
               (multiple-value-bind (message size) (funcall next)
                 (when (enqueue inbox message size) (return)))))
           (setf drain t))
      (unless drain
        (miricl-threads:without-interrupts
          (setf (inbox-jobs inbox) nil)
          (when (inbox-active inbox) (setf (job-cancelled (inbox-active inbox)) t))
          (miricl-net:close-socket socket :abort t)))
      (miricl-threads:signal-semaphore (inbox-ready inbox))
      (miricl-threads:join-thread worker))
    (if (eq (session-state session) :exited) 0 1)))

(js:define-import claim-stdio ("miriclLsp" "claim") () :i32)

(defun serve-stdio ()
  "Serve one LSP session over the host’s standard streams and return its exit status."
  (unless (js:available-p) (error "LSP requires a JavaScript host."))
  (let ((id (claim-stdio)))
    (unless (plusp id) (error "Standard I/O is unavailable."))
    (serve (miricl-net::%adopt :stream id) t)))

(defstruct server listener thread peers closed)
(defvar *servers* (make-hash-table))

(defun accept-clients (server)
  (handler-case
      (loop until (server-closed server) do
        (let ((socket (miricl-net:accept (server-listener server))))
          (miricl-threads:without-interrupts
            (if (server-closed server)
                (miricl-net:close-socket socket :abort t)
                (let ((peer (list socket)))
                  (push peer (server-peers server))
                  (setf (cdr peer)
                        (miricl-threads:make-thread
                         (lambda ()
                           (unwind-protect
                                (handler-case (serve socket) (error () nil))
                             (miricl-net:close-socket socket :abort t)
                             (miricl-threads:without-interrupts
                               (setf (server-peers server) (delete peer (server-peers server))))))
                         :name "LSP reader")))))))
    (miricl-net:socket-error () nil)))

(defun start-server (&key port)
  "Listen on an authorized loopback port and return the bound port."
  (unless (js:available-p) (error "LSP requires a JavaScript host."))
  (let* ((listener (miricl-net:listen-loopback port))
         (bound (miricl-net:local-port listener))
         (server (make-server :listener listener)))
    (unwind-protect
         (miricl-threads:without-interrupts
           (setf (server-thread server)
                 (miricl-threads:make-thread (lambda () (accept-clients server)) :name "LSP listener")
                 (gethash bound *servers*) server)
           bound)
      (unless (server-thread server) (miricl-net:close-socket listener)))))

(defun stop-server (port)
  "Close the listener and release all of its client sessions."
  (let ((server nil) (peers nil))
    (miricl-threads:without-interrupts
      (setf server (or (gethash port *servers*) (error "No LSP server on ~S." port))
            (server-closed server) t peers (copy-list (server-peers server)))
      (remhash port *servers*)
      (miricl-net:close-socket (server-listener server))
      (dolist (peer peers) (miricl-net:close-socket (car peer) :abort t)))
    (miricl-threads:join-thread (server-thread server))
    (dolist (peer peers) (miricl-threads:join-thread (cdr peer)))
    port))

(miriclj::install-var "lsp.server" "start-server"
  (lambda (&rest args)
    (unless (and (= (length args) 2) (eq (first args) (miriclj::keyword-value "port")))
      (miriclj::raise-clj :argument "Use (lsp.server/start-server :port <port>)"))
    (start-server :port (second args))))
(miriclj::install-var "lsp.server" "stop-server" #'stop-server)
