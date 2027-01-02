;;;; Pipes, TCP connections and asynchronous programs. The editor owns the
;;;; buffers and markers. Only Lisp wait points dispatch process events.
(in-package #:miriel)

(defstruct el-process name pipe buffer mark status command query filter sentinel plist
  pid (exit-status 0) handle stderr (thread *el-thread*) waiter
  decoding encoding pending-output pending-error contact)
(setf (gethash 'el-process *el-struct-types*) (el-intern "process"))
(el-defvar (el-intern "process-connection-type") nil)
(el-defvar (el-intern "delete-exited-processes") t)
(el-defvar (el-intern "process-error-pause-time") 1)
(el-defvar (el-intern "coding-system-for-write") nil)
(defvar *el-processes* nil)
(defvar *el-attach-process* nil)
(defvar *el-detach-process* nil)
(defvar *el-buffer-process* nil)
(defvar *el-process-output* nil)
(defvar *el-process-waiters* nil)

;; An in-image peer owns the other end of this pipe. Keep its octets
;; separate from the editor's filter, which runs only at a wait point.
(defstruct el-local-stream sender interrupt events tail closed)
(js:define-import el-host-process-ready ("miriel" "processReady") () :void)

(defun el-local-process-p (process)
  (el-local-stream-p (el-process-handle process)))

(defun el-process-wake ()
  ;; A synchronous host callback can signal a semaphore, but cannot
  ;; wait or run a filter. Each waiter registers before inspecting the
  ;; queue, so an event between the inspection and the wait is retained.
  (miricl-threads:without-interrupts
    (let ((waiters *el-process-waiters*))
      (setq *el-process-waiters* nil)
      (dolist (gate waiters) (miricl-threads:signal-semaphore gate))))
  (values))

(defun el-process-state-changed (process)
  (el-process-wake)
  ;; A display can also be idle outside the VM with no pending wait.
  (let ((handle (el-process-handle process)))
    (when (and (el-local-stream-p handle) (el-local-stream-events handle)
               (not (el-process-command process)) (not (eq (el-process-filter process) t)))
      (el-host-process-ready))))

(setf (gethash 'el-process *el-order-keys*) #'el-process-name)

(setf (gethash 'el-process *el-object-printers*)
      (lambda (process out noescape)
        (if noescape (write-string (el-process-name process) out)
            (format out "#<process ~A>" (el-process-name process)))))

(defun el-check-process (object)
  (if (el-process-p object) object (el-wrong-type "processp" object)))

(defun el-get-process (name)
  (cond ((el-process-p name) name)
        ((el-string-p name)
         (find (el-string name) *el-processes* :key #'el-process-name :test #'equal))
        (t (el-wrong-type "stringp" name))))

(defun el-resolve-process (object)
  ;; A process name takes precedence over a buffer name. Nil means the
  ;; current buffer when used as a designator for an operation.
  (or (and (or (el-string-p object) (el-process-p object)) (el-get-process object))
      (and *el-buffer-process* (funcall *el-buffer-process* object))
      (el-error "No process for ~A" (print-elisp object))))

(defun el-process-network-p (process)
  (and (not (el-process-pipe process)) (el-process-contact process)))

(defun el-process-server-p (process)
  (and (el-process-network-p process) (el-option (el-process-contact process) ":server")))

(defun el-check-process-coding (name)
  ;; Stateful conversions need their own incremental decoder. Never
  ;; silently apply a fresh string decoder to every chunk of such a stream.
  (let* ((spec (el-coding name)) (base (el-coding-base spec))
         (attrs (el-coding-plist spec))
         (sets (el-option attrs ":charset-list")))
    (unless (or (member (el-symbol-name base)
                        '("no-conversion" "raw-text" "utf-8" "utf-8-emacs"
                          "undecided" "prefer-utf-8" "iso-latin-1" "iso-latin-5" "iso-latin-9")
                        :test #'equal)
                ;; The editor supplies single-byte Mule charset codecs.
                (and (eq (el-coding-category spec) (el-intern "coding-category-charset"))
                     (consp sets) (el-list-length sets) (el-fboundp (el-intern "charset-plist"))
                     (not (el-option attrs ":pre-write-conversion"))
                     (not (el-option attrs ":post-read-conversion"))
                     (loop for set in sets
                           always (eql 1 (el-option (el-funcall (el-intern "charset-plist") set)
                                                    ":dimension")))))
      (el-error "Unsupported process coding system: ~A" (print-elisp name))))
  name)

(defun el-prepare-process (name pipe query &optional command stop filter sentinel plist coding buffer contact)
  (let* ((read (if coding (if (consp coding) (car coding) coding)
                   (el-value (el-intern "coding-system-for-read"))))
         (write (if coding (if (consp coding) (cdr coding) coding)
                    (el-value (el-intern "coding-system-for-write"))))
         (operation (el-intern "find-operation-coding-system"))
         (defaults (or (and (or (not read) (not write)) (el-fboundp operation)
                            (cond ((first command)
                                   (apply #'el-funcall operation (el-intern "start-process") name buffer command))
                                  ((and contact (not pipe) (not coding) (el-option contact ":service"))
                                   (el-funcall operation (el-intern "open-network-stream") name buffer
                                               (el-option contact ":host") (el-option contact ":service")))))
                       (el-value (el-intern "default-process-coding-system")))))
    (when (and (consp defaults) (not (and (or pipe contact) coding)))
      (setq read (or read (car defaults)) write (or write (cdr defaults))))
    (make-el-process :name name :pipe pipe :query query
                   :decoding (el-check-process-coding read)
                   :encoding (el-check-process-coding write)
                   :status (el-intern (cond (stop "stop") (pipe "open") (t "run")))
                   :command (if stop t (copy-list command))
                   :filter (or filter (el-intern "internal-default-process-filter"))
                   :sentinel (or sentinel (el-intern "internal-default-process-sentinel"))
                   :plist (copy-list plist) :contact (copy-list contact))))

(defun el-register-process (process)
  (let ((name (el-process-name process)))
    (setf (el-process-name process)
          (loop for index from 0
                for candidate = (if (zerop index) name (format nil "~A<~D>" name index))
                unless (el-get-process candidate) return candidate)))
  (push process *el-processes*))

(defun el-connect-process (process target stderr &optional start)
  (let* ((command (unless (or (el-process-pipe process) (el-process-network-p process))
                    (el-process-command process)))
         (new-pipe (when (and stderr (not (el-process-p stderr)))
                     (el-prepare-process (concatenate 'string (el-process-name process) " stderr")
                                         t (el-process-query process))))
         (errors (or new-pipe stderr))
         (registered nil))
    (miricl-threads:without-interrupts
      (unwind-protect
           (progn
             (cond (*el-attach-process*
                    (funcall *el-attach-process* process target)
                    (when new-pipe (funcall *el-attach-process* new-pipe stderr)))
                   ((or target new-pipe) (el-error "Process buffers require an editor")))
             (when (and (el-process-p stderr)
                        (not (and (el-process-pipe stderr) (not (el-process-handle stderr))
                                  (member stderr *el-processes*)
                                  (not (eq (el-process-status stderr) (el-intern "closed"))))))
               (el-error "Expected an available pipe process for :stderr"))
             ;; Publish both endpoints only after a successful launch. Each
             ;; consumes its own stream, including its own terminal event.
             (when start (funcall start process))
             (when (first command)
               (multiple-value-bind (handle pid)
                   (el-run-process (car command) (cdr command)
                                   :wake #'el-process-wake :separate (not (null errors)))
                 (setf (el-process-handle process) handle (el-process-pid process) pid)))
             (when new-pipe (el-register-process new-pipe))
             (el-register-process process)
             (when errors
               (setf (el-process-stderr process) errors
                     (el-process-handle errors) (el-process-handle process)))
             (setq registered t))
        ;; Only undo resources created here. A supplied stderr pipe is
        ;; still usable after a failed launch and receives no sentinel.
        (unless registered
          (when (el-process-handle process) (el-process-control process "dispose"))
          (dolist (endpoint (list process new-pipe))
            (when endpoint
              (setq *el-processes* (delete endpoint *el-processes*))
              (when (and *el-detach-process* (el-process-mark endpoint))
                (funcall *el-detach-process* endpoint)))))))
    process))

(defun el-local-pipe (name connect)
  ;; CONNECT takes a receiver and returns a sender and optional interrupt
  ;; function. Sender and receiver take octets, with NIL for EOF.
  (let* ((coding (el-intern "utf-8-emacs-unix"))
         (contact (list (el-intern ":name") name (el-intern ":coding") coding
                        (el-intern ":noquery") t (el-intern ":buffer") nil))
         (handle (make-el-local-stream)))
    (el-connect-process
     (el-prepare-process name t nil nil nil nil nil nil coding nil contact) nil nil
     (lambda (process)
       (setf (el-process-handle process) handle)
       (flet ((receive (bytes)
                (miricl-threads:without-interrupts
                  (when (and (eq (el-process-handle process) handle)
                             (not (el-local-stream-closed handle)))
                    (unless (or (null bytes) (el-byte-string-p bytes))
                      (el-error "Expected octets from local process ~A" name))
                    (unless bytes (setf (el-local-stream-closed handle) t))
                    ;; An empty chunk flushes a split character before
                    ;; the terminal status, as on host-backed streams.
                    (let ((cell (if bytes (list bytes) (list "" 0))))
                      (if (el-local-stream-tail handle)
                          (setf (cdr (el-local-stream-tail handle)) cell)
                          (setf (el-local-stream-events handle) cell))
                      (setf (el-local-stream-tail handle) (last cell)))
                    (el-process-state-changed process)))))
         (multiple-value-bind (send interrupt) (funcall connect #'receive)
           (setf (el-local-stream-sender handle) send
                 (el-local-stream-interrupt handle) interrupt)))))))

(defun el-open-process (args pipe)
  (unless args (return-from el-open-process nil))
  (when (oddp (length args)) (el-signal "malformed-keyword-arg-list"))
  (flet ((arg (key) (el-plist-get args (el-intern key))))
    (when (and (not pipe) (arg ":file-handler") (el-fboundp (el-intern "find-file-name-handler")))
      (let* ((operation (el-intern "make-process"))
             (handler (el-funcall (el-intern "find-file-name-handler")
                                  (el-value (el-intern "default-directory")) operation)))
        (when handler (return-from el-open-process (apply #'el-funcall handler operation args)))))
    (let ((name (arg ":name")) (stop (arg ":stop"))
          (command (unless pipe (arg ":command")))
          (stderr (unless pipe (arg ":stderr")))
          (query (not (arg ":noquery")))
          (plist (and pipe (arg ":plist")))
          (buffer (el-plist-member args (el-intern ":buffer"))))
      (unless (el-string-p name) (el-error "Expected a string for :name"))
      (setq name (el-string name))
      (when (and stop (not pipe)) (el-wrong-type "null" stop))
      (el-list-length command)
      (el-list-length plist)
      (unless pipe
        ;; No target offers a pty. As on Emacs builds without ptys,
        ;; validate the requested stream types and use pipes for both.
        (let ((type (arg ":connection-type")))
          (dolist (stream (if (consp type) (list (car type) (cdr type)) (list type)))
            (unless (or (null stream) (eq stream (el-intern "pipe")) (eq stream (el-intern "pty")))
              (el-signal "file-error" (list "Unknown connection type" stream))))))
      (when (first command)
        (dolist (item command) (el-process-string item))
        (el-require-process-host (first command) (rest command)))
      (when (and stderr (not (first command))) (el-wrong-type "stringp" nil))
      ;; Omitting :buffer on a pipe differs from explicitly passing nil.
      ;; An ordinary process defaults to nil.
      (el-connect-process
       (el-prepare-process name pipe query command stop (arg ":filter") (arg ":sentinel") plist
                           (arg ":coding") (second buffer) (when pipe args))
       (if buffer (second buffer) (and pipe *el-attach-process* name))
       stderr))))

(defun el-notify-process (process message &optional filterp)
  (let ((*el-match-data* nil) (*el-match-buffer* nil) (mark (el-intern "deactivate-mark")))
    (el-with-inhibited-quit
      (progv (list mark) (list (el-binding-value mark (el-cell mark)))
        (handler-case
            (el-funcall (if filterp (el-process-filter process) (el-process-sentinel process))
                        process message)
          (elisp-error (condition)
            (when (or (el-value (el-intern "debug-on-error"))
                      (not (el-condition-p (el-error-symbol condition) (el-intern "error"))))
              (error condition))
            (el-funcall (el-intern "message")
                        (if filterp "Error in process filter: %S" "Error in process sentinel: %S")
                        (el-error-descriptor condition))
            (let ((pause (el-value (el-intern "process-error-pause-time"))))
              (when (and (realp pause) (plusp pause)) (el-wait-with-timers pause)))))))))

(defvar *el-notify-process* #'el-notify-process)

(defun el-process-control (process operation &optional argument)
  (declare (ignorable process operation argument))
  (when (el-local-process-p process)
    (let* ((handle (el-process-handle process))
           (sender (el-local-stream-sender handle)))
      (return-from el-process-control
        (cond ((equal operation "pending") (length (el-local-stream-events handle)))
              ((or (not sender) (el-local-stream-closed handle))
               (if (equal operation "write") :closed nil))
              ((equal operation "write") (funcall sender argument) t)
              ((or (equal operation "end") (equal operation "dispose"))
               (setf (el-local-stream-sender handle) nil)
               (when (equal operation "dispose") (setf (el-local-stream-closed handle) t))
               (funcall sender nil)
               t)
              (t (el-error "Unsupported local process operation ~A" operation))))))
  (miricl:target-case
    (:browser)
    (:wasi)
    (t
     (let* ((handle (or (el-process-handle process) (el-error "Process is closed")))
            (value (js:from-js
                    (cond ((equal operation "write") (js:invoke handle operation (el-string argument)))
                          (argument (js:invoke handle operation argument))
                          (t (js:invoke handle operation))))))
       (if (eq value js:+null+) :closed value)))))

(defun el-process-live-p (process)
  ;; A child can have exited with output and a sentinel still to deliver.
  ;; Keep waiting until EL-FINISH-PROCESS publishes the terminal event.
  (let ((status (el-process-status process)))
    (or (eq status (el-intern "run")) (eq status (el-intern "open"))
        (eq status (el-intern "connect")) (eq status (el-intern "listen"))
        (eq status (el-intern "stop")))))

(defun el-process-exit-result (process &optional event)
  ;; Without a queued event, observe only a real child's exit. Its stderr
  ;; pipe shares the handle but has its own independent EOF and sentinel.
  (declare (ignorable process event))
  (miricl:target-case
    (:browser)
    (:wasi)
    (t
     (unless event
       (let ((handle (el-process-handle process)))
         (when (and handle (el-process-pid process))
           (setq event (js:from-js (js:property handle "exit"))))))
     (when event
       (let ((signal (js:from-js (js:property event "signal"))))
         (values (el-from-js (js:property event "status"))
                 (when (stringp signal) signal)))))))

(defun el-process-reason (code signal)
  (format nil "~A~%"
          (cond (signal
                 (cond ((equal signal "SIGKILL") "killed")
                       ((equal signal "SIGINT") "interrupt")
                       ((equal signal "SIGTERM") "terminated")
                       ((equal signal "SIGQUIT") "quit")
                       ((equal signal "SIGHUP") "hangup")
                       (t (string-downcase signal))))
                ((zerop code) "finished")
                (t (format nil "exited abnormally with code ~D" code)))))

(defun el-finish-process (process code signal &optional delete)
  ;; Publish the final state and detach the handle before invoking Lisp.
  ;; A sentinel can delete this object again or reuse its old name.
  (let* ((pipe (el-process-pipe process)) (network (el-process-network-p process))
         (failed (and network (not delete) (eq (el-process-status process) (el-intern "connect"))))
         errors)
    (when (miricl-threads:without-interrupts
            ;; A failed nonblocking connect remains registered.  Its
            ;; sentinel can explicitly close it, resetting the exit code
            ;; and delivering "deleted" to the then-current sentinel.
            (when (and (not failed) (el-value (el-intern "delete-exited-processes")))
              (setq *el-processes* (delete process *el-processes*)))
            (when (or (el-process-live-p process)
                      (and delete network (eq (el-process-status process) (el-intern "failed"))))
              (when (and (or delete network) (el-process-handle process))
                (when delete
                  (multiple-value-bind (status cause) (el-process-exit-result process)
                    (when status (setq code status signal cause))))
                (el-process-control process (if (and pipe (not (el-local-process-p process)))
                                                "discardStderr" "dispose"))
                (setq errors (el-process-stderr process)))
              (setf (el-process-handle process) nil (el-process-stderr process) nil
                    (el-process-exit-status process) code
                    (el-process-status process)
                    (el-intern (cond (failed "failed") ((or network pipe) "closed")
                                     (signal "signal") (t "exit"))))))
      (el-process-wake)
      ;; Deleting the child disposes both streams. A sentinel that waits
      ;; on the other endpoint must see it closed already.
      (unwind-protect
           (when (and errors (el-process-handle errors)) (el-finish-process errors 0 nil))
        (miricl-threads:with-interrupts
          (funcall *el-notify-process* process
                   (cond (failed (format nil "failed with code ~D~%" code))
                         (network (format nil "~A~%" (if delete "deleted" "connection broken by remote peer")))
                         (t (el-process-reason code signal)))))))))

(defun el-delete-process (&optional object)
  (let ((process (el-resolve-process object)))
    (unwind-protect
         (if (or (el-process-pipe process) (el-process-network-p process))
             (el-finish-process process 0 nil t)
             (el-finish-process process 9 "SIGKILL" t))
      ;; With automatic deletion disabled the sentinel still sees the
      ;; process by name.  Explicit deletion always removes it on return.
      (miricl-threads:without-interrupts
        (setq *el-processes* (delete process *el-processes*)))))
  nil)

(defun el-process-owner (process)
  ;; The main Elisp thread spans many native host callbacks. A finished
  ;; child thread releases its processes even if its Lisp object survives.
  (let ((thread (el-process-thread process)))
    (if (or (not thread) (eq thread *el-main-thread*) (el-thread-native thread))
        thread
        (setf (el-process-thread process) nil))))

(defun el-process-readable-p (process)
  (let ((owner (el-process-owner process)) (waiter (el-process-waiter process)))
    (and (or (not owner) (eq owner *el-thread*))
         (or (not waiter) (eq waiter *el-thread*)))))

(defun el-process-contact-put (process key value)
  (setf (el-process-contact process)
        (el-plist-put (el-process-contact process) (el-intern key) value)))

(defun el-connection-status (process)
  (el-intern (cond ((el-process-command process) "stop")
                   ((el-process-server-p process) "listen")
                   (t "open"))))

(miricl:target-case
  (:browser)
  (:wasi)
  (t
   (js:define-import el-host-start-network ("miriel" "startNetwork")
     (:string :i32 :i32 :boolean :i32 :value) :value)

   (defun el-network-endpoint (args server)
     ;; An explicit address overrides the family, hostname and service.
     (let* ((address (el-option args (if server ":local" ":remote")))
            (family (el-option args ":family")) (host (el-option args ":host"))
            (service (el-option args ":service")))
       (when address
         (unless (and (el-vector-p address) (member (length address) '(5 9))
                      (typep (aref address (1- (length address))) '(unsigned-byte 16)))
           (el-error "Malformed network address: ~A" (print-elisp address)))
         (return-from el-network-endpoint
           (values (or (el-format-network-address address t)
                       (el-error "Malformed network address: ~A" (print-elisp address)))
                   (aref address (1- (length address))) (if (= (length address) 5) 4 6))))
       (let* ((ip (cond ((not family) 0) ((eq family (el-intern "ipv4")) 4)
                        ((eq family (el-intern "ipv6")) 6)
                        (t (el-error "Unsupported address family: ~A" (print-elisp family)))))
              (text (if (or (null host) (eq host (el-intern "local")))
                        (if (= ip 6) "::1" "127.0.0.1") (el-process-string host)))
              (port (cond ((and server (eq service t)) 0)
                          ((typep service '(unsigned-byte 16)) service)
                          ((el-string-p service)
                           (let ((s (el-string service))) (el-address-number s 0 (length s) 10 16))))))
         (unless port (el-error "Expected a numeric TCP service: ~A" (print-elisp service)))
         (unless (and (plusp (length text)) (every (lambda (c) (< (char-code c) 128)) text))
           (el-error "Expected a nonempty ASCII hostname: ~A" text))
         (values text port ip))))

   (defun el-network-address (event address port)
     (let* ((text (js:from-js (js:property event address)))
            (vector (and (stringp text) (el-interface-address text (find #\: text)))))
       (unless vector (el-error "Invalid TCP endpoint from host: ~A" text))
       (setf (aref vector (1- (length vector))) (el-from-js (js:property event port)))
       vector))

   (defun el-network-opened (process event)
     (let ((local (el-network-address event "local" "localPort")))
       (el-process-contact-put process ":local" local)
       (if (el-process-server-p process)
           ;; A :local vector can override :service or omit it altogether.
           (el-process-contact-put process ":service" (aref local (1- (length local))))
           (el-process-contact-put process ":remote" (el-network-address event "remote" "remotePort"))))
     (setf (el-process-status process) (el-connection-status process)))

   (defun el-start-network (process host port family server backlog nowait)
     (let ((operation (if server "make server process failed" "make client process failed")))
       (handler-case
           (let ((handle (el-host-start-network host port family server backlog (js:callback #'el-process-wake))))
             (setf (el-process-handle process) handle
                   (el-process-status process) (el-intern "connect"))
             ;; A synchronous connection has no opening sentinel. Only
             ;; publish it once the host has supplied the actual endpoints.
             (unless nowait
               (miricl-threads:with-interrupts
                 (el-wait-for-events nil (lambda () (plusp (el-process-control process "pending"))) t))
               (let* ((event (js:invoke handle "take" t))
                      (error (js:from-js (js:property event "error"))))
                 (when (stringp error)
                   (el-signal "file-error" (list* operation error (el-process-contact process))))
                 (el-network-opened process event))))
         (js:javascript-error (c)
           (el-signal "file-error"
                      (list* operation (js:from-js (js:property (js:javascript-error-value c) "message"))
                             (el-process-contact process)))))))

   (defun el-open-network (args)
     (unless *el-process-available*
       (el-signal "file-error" (list "Network processes are unavailable in this session")))
     (unless args (return-from el-open-network nil))
     (when (oddp (length args)) (el-signal "malformed-keyword-arg-list"))
     (flet ((arg (key) (el-option args key)))
       (let* ((name (arg ":name")) (buffer (arg ":buffer")) (server (arg ":server"))
              (nowait (arg ":nowait")) (plist (arg ":plist"))
              (backlog (if (integerp server) server 5)))
         (unless (el-string-p name) (el-error "Expected a string for :name"))
         (when (and server nowait) (el-error "`:server' is incompatible with `:nowait'"))
         (unless (and (plusp backlog) (typep backlog '(signed-byte 32)))
           (el-error "Invalid TCP listen backlog: ~A" backlog))
         (when (arg ":type") (el-error "Unsupported connection type: ~A" (print-elisp (arg ":type"))))
         (when (arg ":tls-parameters") (el-error "TLS connections are unavailable"))
         ;; Don't silently open a less restricted connection when the
         ;; host can't honor a requested socket option.
         (dolist (key '(":bindtodevice" ":dontroute" ":keepalive" ":linger"
                        ":nodelay" ":oobinline" ":priority"))
           (when (arg key) (el-error "Unsupported TCP option: ~A" key)))
         (unless (el-option args ":reuseaddr" t) (el-error "Unsupported TCP option: :reuseaddr nil"))
         (unless (el-option args ":filter-multibyte" t)
           (el-error "Unsupported TCP option: :filter-multibyte nil"))
         (el-list-length plist)
         (multiple-value-bind (host port family) (el-network-endpoint args server)
           (el-connect-process
            (el-prepare-process (el-string name) nil (not (arg ":noquery")) nil (arg ":stop")
                                (arg ":filter") (arg ":sentinel") plist (arg ":coding") buffer args)
            buffer nil
            (lambda (process)
              (el-start-network process host port family (not (null server)) backlog nowait)))))))

   (defun el-accept-network-client (server event)
     ;; Inherit the current server state at accept time, including a
     ;; private copy of its plist. The log runs before the opening sentinel.
     (let ((handle (js:property event "client")) client)
       (unwind-protect
            (let* ((remote (el-network-address event "remote" "remotePort"))
                   (host (el-format-network-address remote t))
                   (suffix (format nil " <~A>" (el-format-network-address remote)))
                   (name (concatenate 'string (el-process-name server) suffix))
                   (filter (el-process-filter server))
                   (target (when (and *el-attach-process*
                                      (or (eq filter t) (eq filter (el-intern "internal-default-process-filter"))))
                             (if (el-process-buffer server)
                                 (concatenate 'string (el-funcall (el-intern "buffer-name")
                                                                  (el-process-buffer server)) suffix)
                                 name)))
                   (contact (el-process-contact server))
                   (log (el-option contact ":log"))
                   (plist (el-process-plist server))
                   (coding (cons (el-process-decoding server) (el-process-encoding server))))
              (el-list-length plist)
              (let ((process (el-prepare-process name nil t nil nil filter (el-process-sentinel server)
                                                 plist coding target contact)))
                (el-process-contact-put process ":server" nil)
                (el-process-contact-put process ":host" host)
                (el-process-contact-put process ":service" (aref remote (1- (length remote))))
                (el-network-opened process event)
                (setf (el-process-thread process) (el-process-thread server)
                      (el-process-handle process) handle)
                (setq client (el-connect-process process target nil)))
              (miricl-threads:with-interrupts
                (when log (el-funcall log server client (format nil "accept from ~A~%" host)))
                (when (el-process-live-p client)
                  (funcall *el-notify-process* client (format nil "open from ~A~%" host)))))
         (unless client (js:invoke handle "dispose")))))))

(defvar *el-network-primitive* nil)

(defun el-initialize-network-processes ()
  ;; A portable image may move between Node, a detached host and the browser.
  (miricl:target-case
    (:browser)
    (:wasi)
    (t
     (let ((name (el-intern "make-network-process")) (features (el-intern "features")))
       (cond (*el-process-available*
              (setq *el-network-primitive*
                    (def-el "make-network-process" (&rest args) (el-open-network args)))
              (el-provide name
                          (list (list (el-intern ":family") (el-intern "ipv4"))
                                (list (el-intern ":family") (el-intern "ipv6"))
                                (list (el-intern ":server") t)
                                (list (el-intern ":service") t)
                                (list (el-intern ":nowait") t))))
             (*el-network-primitive*
              (when (eq *el-network-primitive* (el-symbol-function name))
                (el-store-function name *el-void*))
              (el-set features (remove name (el-value features)))
              (el-put name (el-intern "subfeatures") nil)))))))

(defun el-process-chunk-end (bytes spec)
  ;; A split CRLF or UTF-8 character belongs to the next read. Keep
  ;; each descriptor's suffix separate even when filters receive both.
  (let ((size (length bytes)) (eol (el-coding-eol spec)))
    (cond ((and (or (vectorp eol) (eql eol 1)) (= (aref bytes (1- size)) 13))
           (1- size))
          ((member (el-coding-category spec)
                   (list (el-intern "coding-category-utf-8") (el-intern "coding-category-undecided")))
           (loop for i downfrom (1- size) to (max 0 (- size 4))
                 for byte = (aref bytes i)
                 unless (<= #x80 byte #xbf)
                   return (if (and (<= #xc2 byte #xf8) (< (- size i) (el-multibyte-width byte)))
                              i size)
                 finally (return size)))
          (t size))))

(defun el-process-decode (process text stderr)
  (let* ((coding (el-process-decoding process))
         (spec (el-coding coding))
         (pending (if stderr (el-process-pending-error process) (el-process-pending-output process)))
         (bytes (if (stringp text) (map '(vector (unsigned-byte 8)) #'char-code text) text)))
    (when pending (setq bytes (concatenate '(vector (unsigned-byte 8)) pending bytes)))
    (let* ((end (if (zerop (length text)) (length bytes) (el-process-chunk-end bytes spec)))
           (tail (when (< end (length bytes)) (subseq bytes end))))
      (if stderr (setf (el-process-pending-error process) tail)
          (setf (el-process-pending-output process) tail))
      (when (zerop end) (return-from el-process-decode :partial))
      (when tail (setq bytes (subseq bytes 0 end))))
    (multiple-value-bind (result used)
        (if (eq (el-coding-base spec) (el-intern "no-conversion"))
            (values bytes coding)
            (el-convert-string bytes coding nil t))
      (setf (el-process-decoding process) used)
      (el-set (el-intern "last-coding-system-used") used)
      (if (eq (el-coding-base spec) (el-intern "raw-text"))
          (el-utf8-encode result) result))))

(defun el-take-process-event (process)
  ;; Drain pending chunks before terminal status. Network connections
  ;; also report opening and accept events at the same Lisp wait points.
  (when (el-local-process-p process)
    (let* ((handle (el-process-handle process))
           (event (car (el-local-stream-events handle))))
      (return-from el-take-process-event
        (when (and event (not (el-process-command process)) (not (eq (el-process-filter process) t)))
          (pop (el-local-stream-events handle))
          (unless (el-local-stream-events handle) (setf (el-local-stream-tail handle) nil))
          (if (integerp event) event (el-process-decode process event nil))))))
  (miricl:target-case
    (:browser)
    (:wasi)
    (t
     (let* ((pipe (el-process-pipe process)) (network (el-process-network-p process))
            (read (cond (network (and (not (el-process-command process))
                                      (or (not (eq (el-process-filter process) t))
                                          (not (null (el-process-server-p process))))))
                        ((or (eq (el-process-filter process) t)
                             (and pipe (eq (el-process-command process) t))) "discard-on-exit")
                        (t t)))
            (event (js:invoke (el-process-handle process) "take"
                              (unless pipe read) (when pipe read))))
       (unless (eq (js:from-js event) js:+null+)
         (let ((text (js:from-js (js:property event "output"))))
           (cond ((stringp text) (el-process-decode process text
                                   (eq t (js:from-js (js:property event "fromError")))))
                 (pipe 0)
                 ((and network (eq t (js:from-js (js:property event "open"))))
                  (el-network-opened process event)
                  (miricl-threads:with-interrupts
                    (funcall *el-notify-process* process (format nil "open~%")))
                  :partial)
                 ((and network (not (eq js:+undefined+ (js:from-js (js:property event "client")))))
                  (el-accept-network-client process event)
                  :partial)
                 (t (el-process-exit-result process event)))))))))

(defun el-read-process-output (process)
  ;; Drain the events pending on entry. A continuously writing child
  ;; must still give other processes, timers and timeouts their turn.
  (miricl-threads:without-interrupts
    (when (and (el-process-handle process) (el-process-readable-p process))
      (let ((count (truncate (el-process-control process "pending")))
            (waiter (el-process-waiter process)) output)
        (when (plusp count)
          (setf (el-process-waiter process) *el-thread*)
          (unwind-protect
               (loop repeat count
                     while (and (el-process-handle process) (el-process-readable-p process)) do
                 (multiple-value-bind (event signal) (el-take-process-event process)
                   (cond ((null event) (return))
                         ((eq event :partial))
                         ((el-string-p event)
                          (setq output t)
                          (miricl-threads:with-interrupts
                            (funcall *el-notify-process* process event t)))
                         (t (el-finish-process process event signal)))))
            (setf (el-process-waiter process) waiter)))
        output))))

(defun el-dispatch-process-output (&optional target only)
  ;; Older endpoints include any separately registered stderr pipe.
  ;; A filter may itself wait or delete a process. Only output from
  ;; TARGET satisfies a targeted wait, but any filter can queue timers.
  (let (output any)
    (dolist (process (if only (list target) (reverse *el-processes*)) (values output any))
      (when (el-read-process-output process)
        (setq any t)
        (when (or (not target) (eq target process)) (setq output t))))))

(defun el-poll-process-host (target)
  ;; A zero timeout must also see data still in the OS. Give Node one
  ;; nonblocking I/O poll when its event queue had no matching output.
  (declare (ignorable target))
  (miricl:target-case
    (:browser)
    (:wasi)
    (t
     (flet ((eligible (p)
              (and (el-process-handle p) (not (el-local-process-p p))
                   (el-process-readable-p p))))
       (when (and *el-process-available* (js:can-await-p)
                  (if target (eligible target) (some #'eligible *el-processes*)))
         (el-thread-wait
          (lambda ()
            ;; From an I/O callback the first immediate can run in the
            ;; same turn. The second runs after the next I/O poll.
            (let ((timers (js:invoke (js:global "process") "getBuiltinModule" "node:timers/promises")))
              (js:await-invoke (js:invoke timers "setImmediate") "then"
                               (js:property timers "setImmediate")))))
         t)))))

(defun el-accept-process-output (&optional process seconds millisec just-this-one)
  (when process (el-check-process process))
  (when (and millisec (not (typep millisec 'fixnum))) (el-wrong-type "fixnump" millisec))
  (when (and millisec seconds (not (typep seconds 'fixnum))) (el-wrong-type "fixnump" seconds))
  (when (and seconds (not (realp seconds))) (el-wrong-type "numberp" seconds))
  (when (or (el-infinite-p seconds) (el-nan-p seconds)) (el-error "Invalid process timeout"))
  (let ((end (el-wait-deadline (cond (millisec (+ (or seconds 0) (/ millisec 1000)))
                                     (seconds seconds) ((not process) 0))))
        (only (and process just-this-one))
        (acquired nil))
    (unwind-protect
         (eq t (el-wait-for-events end
                 (lambda ()
                   (when process
                     (miricl-threads:without-interrupts
                       (let ((owner (el-process-owner process)))
                         (when (and owner (not (eq owner *el-thread*)))
                           (el-error "Process ~A is locked to another thread" (el-process-name process))))
                       (unless (el-process-waiter process)
                         (setf (el-process-waiter process) *el-thread* acquired t))))
                   (multiple-value-bind (output any) (el-dispatch-process-output process only)
                     (when (and (eql end 0) (not output)
                                (or (not process) (el-process-live-p process))
                                (el-poll-process-host (and only process)))
                       (multiple-value-bind (received more) (el-dispatch-process-output process only)
                         (setq output received any (or any more))))
                     ;; Like process.c, check a timed wait's deadline before
                     ;; running timers again. Reading the requested process
                     ;; switches to polling, which still runs due timers.
                     (when (and any (not (integerp only))
                                (or (and process output) (not end) (zerop end)
                                    (< (get-internal-real-time) end)))
                       (el-check-timers))
                     (or output (and process (not (el-process-live-p process)) :closed))))
                 (integerp only)))
      (when acquired
        (setf (el-process-waiter process) nil)
        (el-process-wake)))))

(defun el-await-network (process)
  (when (eq (el-process-status process) (el-intern "connect"))
    (el-wait-for-events nil
      (lambda ()
        (unless (el-process-readable-p process)
          (el-error "Process ~A is locked to another thread" (el-process-name process)))
        (el-read-process-output process)
        (not (eq (el-process-status process) (el-intern "connect")))))))

(defun el-active-child (object &optional stream)
  (let ((process (el-resolve-process object)))
    (when stream (el-await-network process))
    (unless (and (el-process-handle process)
                 (or (el-process-pid process)
                     (and stream (or (el-local-process-p process)
                                     (and (el-process-network-p process) (not (el-process-server-p process)))))))
      (el-error "Process ~A is not running a program" (el-process-name process)))
    process))

(defun el-process-send-string (object string)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (let* ((process (el-active-child object t))
         (coding (el-coding-ending (or (el-process-encoding process) (el-intern "raw-text")) 0))
         (bytes (el-convert-string string coding t t))
         (state (el-process-control process "write" bytes)))
    (setf (el-process-encoding process) coding)
    (el-set (el-intern "last-coding-system-used") coding)
    ;; A false result means the host already accepted this chunk. Wait
    ;; for drain without sending it twice, accepting output in the meantime.
    (unless state
      (setq state (el-wait-for-events nil
                    (lambda ()
                      (el-dispatch-process-output)
                      (if (el-process-handle process)
                          (el-process-control process "writable") :closed)))))
    (when (eq state :closed) (el-error "Process ~A input is closed" (el-process-name process))))
  nil)

(def-el "process-send-region" (process start end)
  (unless *el-process-region* (el-error "Buffer process input requires an editor"))
  (unless start (el-wrong-type "integer-or-marker-p" start))
  (unless end (el-wrong-type "integer-or-marker-p" end))
  (el-process-send-string process (funcall *el-process-region* start end nil)))
(def-el "process-send-eof" (&optional process)
  (unless (el-process-control (el-active-child process t) "end")
    (el-error "Process input is closed"))
  process)

;; Only signal processes belonging to this session. Pipes lack a
;; controlling terminal, so CURRENT-GROUP has no effect.
(defun el-send-process-signal (object signal)
  (when (equal signal "SIGINT")
    (let ((handle (el-process-handle (el-resolve-process object))))
      (when (and (el-local-stream-p handle) (el-local-stream-interrupt handle))
        (funcall (el-local-stream-interrupt handle))
        (return-from el-send-process-signal (values object 0)))))
  ;; Only signal-process reports the delivery status. A child can exit
  ;; before the next wait drains its output and runs its sentinel.
  (let ((state (el-process-control (el-active-child object) "kill" signal)))
    (unless state (el-error "Cannot send signal ~A to ~A" signal (print-elisp object)))
    (values object (if (eq state :closed) -1 0))))

(el-defvar (el-intern "interrupt-process-functions")
           (list (el-intern "internal-default-interrupt-process")))
(el-defvar (el-intern "signal-process-functions")
           (list (el-intern "internal-default-signal-process")))
(def-el "interrupt-process" (&optional process current-group)
  (el-run-hook (el-intern "interrupt-process-functions") (list process current-group) :success))
(def-el "internal-default-interrupt-process" (&optional process current-group)
  (declare (ignore current-group))
  (el-send-process-signal process "SIGINT"))
(def-el "signal-process" (process signal &optional remote)
  (el-run-hook (el-intern "signal-process-functions") (list process signal remote) :success))
(def-el "internal-default-signal-process" (process signal &optional remote)
  (when remote (el-error "Remote process signals are unavailable"))
  (when (and (el-string-p process) (not (el-get-process process)))
    (let ((text (el-string process)))
      (when (and (plusp (length text)) (every #'digit-char-p text))
        (setq process (parse-integer text)))))
  (when (integerp process)
    (setq process (or (find process *el-processes* :key #'el-process-pid)
                      (el-error "No child process with PID ~D" process))))
  (unless (integerp signal)
    (let ((name (string-upcase (el-symbol-name (el-check-symbol signal)))))
      (setq signal (if (eql 0 (search "SIG" name)) name (concatenate 'string "SIG" name)))))
  (nth-value 1 (el-send-process-signal process signal)))
(def-el "kill-process" (&optional process current-group)
  (declare (ignore current-group))
  (el-send-process-signal process "SIGKILL"))
(def-el "quit-process" (&optional process current-group)
  (declare (ignore current-group))
  (el-send-process-signal process "SIGQUIT"))

(defun el-stop-process (object stop)
  (let ((process (el-resolve-process object)))
    (if (or (el-process-pipe process) (el-process-network-p process))
        (progn
          (el-await-network process)
          (unless (el-process-live-p process) (el-error "Process is closed"))
          (setf (el-process-command process) stop
                (el-process-status process) (el-connection-status process))
          (el-process-state-changed process))
        (el-send-process-signal process (if stop "SIGTSTP" "SIGCONT"))))
  object)
(def-el "stop-process" (&optional process current-group)
  (declare (ignore current-group))
  (el-stop-process process t))
(def-el "continue-process" (&optional process current-group)
  (declare (ignore current-group))
  (el-stop-process process nil))

(el-primitives
 ("processp" (object) el-process-p)
 ("get-process" (name) el-get-process)
 ("process-send-string" (process string) el-process-send-string)
 ("accept-process-output" (&optional process seconds millisec just-this-one) el-accept-process-output)
 ("delete-process" (&optional process) el-delete-process))
(def-el "make-process" (&rest args) (el-open-process args nil))
(def-el "make-pipe-process" (&rest args) (el-open-process args t))
(def-el "process-list" () (copy-list *el-processes*))
(def-el "process-name" (process) (el-process-name (el-check-process process)))
(def-el "process-buffer" (process) (el-process-buffer (el-check-process process)))
(def-el "process-coding-system" (process)
  (el-check-process process)
  (cons (el-process-decoding process) (el-process-encoding process)))
(def-el "set-process-coding-system" (process &optional decoding encoding)
  (el-check-process process)
  (el-check-process-coding decoding)
  (el-check-process-coding encoding)
  (setf (el-process-decoding process) decoding
        (el-process-encoding process) (el-coding-ending (or encoding (el-intern "raw-text")) 0))
  nil)
(def-el "process-type" (process)
  (let ((p (el-resolve-process process)))
    (el-intern (cond ((el-process-pipe p) "pipe") ((el-process-network-p p) "network") (t "real")))))
(def-el "process-contact" (process &optional key no-block)
  (el-check-process process)
  (unless (and no-block (eq (el-process-status process) (el-intern "connect")))
    (el-await-network process)
    (let ((contact (el-process-contact process)))
      (cond ((not (or (el-process-pipe process) contact)) t)
            ((eq key t) (copy-list contact))
            (key (el-plist-get contact key))
            ((el-process-pipe process) t)
            (t (list (el-option contact ":host") (el-option contact ":service")))))))
(def-el "process-status" (process)
  (let ((p (if (el-string-p process) (el-get-process process) (el-resolve-process process))))
    (when p
      (multiple-value-bind (code signal) (el-process-exit-result p)
        (if code (el-intern (if signal "signal" "exit")) (el-process-status p))))))
(def-el "process-command" (process) (el-process-command (el-check-process process)))
(def-el "process-id" (process) (el-process-pid (el-check-process process)))
(def-el "process-exit-status" (process)
  (el-check-process process)
  (or (el-process-exit-result process) (el-process-exit-status process)))
(def-el "process-thread" (process) (el-process-owner (el-check-process process)))
(def-el "set-process-thread" (process thread)
  (el-check-process process)
  (when thread (el-check-thread thread))
  (setf (el-process-thread process) thread)
  (el-process-state-changed process)
  thread)
(def-el "process-tty-name" (process &optional stream)
  (declare (ignore stream)) (el-check-process process) nil)
(def-el "set-process-window-size" (process height width)
  (el-check-process process)
  ;; Pipes have no tty. GNU Emacs validates both unsigned short dimensions
  ;; even when the process has no terminal to resize.
  (dolist (n (list height width))
    (unless (integerp n) (el-wrong-type "integerp" n))
    (unless (typep n '(unsigned-byte 16)) (el-signal "args-out-of-range" (list n 0 65535))))
  nil)
(def-el "process-query-on-exit-flag" (process) (el-process-query (el-check-process process)))
(def-el "set-process-query-on-exit-flag" (process flag)
  (setf (el-process-query (el-check-process process)) (not (null flag))) flag)
(def-el "process-filter" (process) (el-process-filter (el-check-process process)))
(def-el "set-process-filter" (process filter)
  (prog1 (setf (el-process-filter (el-check-process process))
               (or filter (el-intern "internal-default-process-filter")))
    (when (or (el-process-pipe process) (el-process-network-p process))
      (el-process-contact-put process ":filter" (el-process-filter process)))
    (el-process-state-changed process)))
(def-el "process-sentinel" (process) (el-process-sentinel (el-check-process process)))
(def-el "set-process-sentinel" (process sentinel)
  (prog1 (setf (el-process-sentinel (el-check-process process))
               (or sentinel (el-intern "internal-default-process-sentinel")))
    (when (or (el-process-pipe process) (el-process-network-p process))
      (el-process-contact-put process ":sentinel" (el-process-sentinel process)))))
(def-el "process-plist" (process) (el-process-plist (el-check-process process)))
(def-el "set-process-plist" (process plist)
  (el-check-process process)
  (el-list-length plist)
  (setf (el-process-plist process) plist))

(def-el "internal-default-process-filter" (process text)
  (el-check-process process)
  (unless (el-string-p text) (el-wrong-type "stringp" text))
  (when (el-process-buffer process) (funcall *el-process-output* process text t)))
(def-el "internal-default-process-sentinel" (process message)
  (el-check-process process)
  (unless (el-string-p message) (el-wrong-type "stringp" message))
  (when (and (el-process-buffer process)
             (not (eq (el-process-status process) (el-intern "run")))
             (not (eq (el-process-status process) (el-intern "open"))))
    (funcall *el-process-output* process
             (format nil "~%Process ~A ~A" (el-process-name process) (el-string message)) nil)))
