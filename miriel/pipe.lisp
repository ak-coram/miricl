;;;; Pipe connections and asynchronous programs. The editor owns the
;;;; buffers and markers. Only Lisp wait points dispatch process events.
(in-package #:miriel)

(defstruct el-process name pipe buffer mark status command query filter sentinel plist
  pid (exit-status 0) handle stderr (thread *el-thread*) waiter
  decoding encoding pending-output pending-error)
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

(defun el-process-wake ()
  ;; A synchronous host callback can signal a semaphore, but cannot
  ;; wait or run a filter. Each waiter registers before inspecting the
  ;; queue, so an event between the inspection and the wait is retained.
  (miricl-threads:without-interrupts
    (let ((waiters *el-process-waiters*))
      (setq *el-process-waiters* nil)
      (dolist (gate waiters) (miricl-threads:signal-semaphore gate))))
  (values))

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

(defun el-check-process-coding (name)
  ;; Stateful conversions need their own incremental decoder. Never
  ;; silently apply a fresh string decoder to every chunk of such a stream.
  (let ((base (el-coding-base (el-coding name))))
    (unless (member (el-symbol-name base)
                    '("no-conversion" "raw-text" "utf-8" "utf-8-emacs"
                      "undecided" "prefer-utf-8" "iso-latin-1" "iso-latin-5" "iso-latin-9")
                    :test #'equal)
      (el-error "Unsupported process coding system: ~A" (print-elisp name))))
  name)

(defun el-prepare-process (name pipe query &optional command stop filter sentinel plist coding buffer)
  (let* ((read (if coding (if (consp coding) (car coding) coding)
                   (el-value (el-intern "coding-system-for-read"))))
         (write (if coding (if (consp coding) (cdr coding) coding)
                    (el-value (el-intern "coding-system-for-write"))))
         (operation (el-intern "find-operation-coding-system"))
         (defaults (or (and (first command) (or (not read) (not write))
                            (el-fboundp operation)
                            (apply #'el-funcall operation (el-intern "start-process") name buffer command))
                       (el-value (el-intern "default-process-coding-system")))))
    (when (and (consp defaults) (not (and pipe coding)))
      (setq read (or read (car defaults)) write (or write (cdr defaults))))
    (make-el-process :name name :pipe pipe :query query
                   :decoding (el-check-process-coding read)
                   :encoding (el-check-process-coding write)
                   :status (el-intern (cond (stop "stop") (pipe "open") (t "run")))
                   :command (if stop t (copy-list command))
                   :filter (or filter (el-intern "internal-default-process-filter"))
                   :sentinel (or sentinel (el-intern "internal-default-process-sentinel"))
                   :plist (copy-list plist))))

(defun el-register-process (process)
  (let ((name (el-process-name process)))
    (setf (el-process-name process)
          (loop for index from 0
                for candidate = (if (zerop index) name (format nil "~A<~D>" name index))
                unless (el-get-process candidate) return candidate)))
  (push process *el-processes*))

(defun el-connect-process (process target stderr)
  (let* ((command (unless (el-process-pipe process) (el-process-command process)))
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
                           (arg ":coding") (second buffer))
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
  (miricl:target-case
    (:browser)
    (:wasi)
    (t
     (let* ((handle (or (el-process-handle process) (el-error "Process is closed")))
            (value (js:from-js (if argument (js:invoke handle operation argument)
                                   (js:invoke handle operation)))))
       (if (eq value js:+null+) :closed value)))))

(defun el-process-live-p (process)
  (let ((status (el-process-status process)))
    (or (eq status (el-intern "run")) (eq status (el-intern "open"))
        (eq status (el-intern "stop")))))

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
  (let ((pipe (el-process-pipe process)) errors)
    (when (miricl-threads:without-interrupts
            (when (or delete (el-value (el-intern "delete-exited-processes")))
              (setq *el-processes* (delete process *el-processes*)))
            (when (el-process-live-p process)
              (when (and delete (el-process-handle process))
                (el-process-control process (if pipe "discardStderr" "dispose"))
                (setq errors (el-process-stderr process)))
              (setf (el-process-handle process) nil (el-process-stderr process) nil
                    (el-process-exit-status process) code
                    (el-process-status process)
                    (el-intern (cond (pipe "closed") (signal "signal") (t "exit"))))))
      (el-process-wake)
      ;; Deleting the child disposes both streams. A sentinel that waits
      ;; on the other endpoint must see it closed already.
      (unwind-protect
           (when (and errors (el-process-handle errors)) (el-finish-process errors 0 nil))
        (miricl-threads:with-interrupts
          (funcall *el-notify-process* process (el-process-reason code signal)))))))

(defun el-delete-process (&optional object)
  (let ((process (el-resolve-process object)))
    (if (el-process-pipe process)
        (el-finish-process process 0 nil t)
        (el-finish-process process 9 "SIGKILL" t)))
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

(miricl:target-case
  (:browser)
  (:wasi)
  (t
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
            (bytes (map '(vector (unsigned-byte 8)) #'char-code text)))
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
             (el-utf8-encode result) result))))))

(defun el-take-process-event (process)
  ;; Return a text chunk, a numeric terminal status plus optional signal,
  ;; or nil. The host drains pending chunks before the terminal status.
  (declare (ignorable process))
  (miricl:target-case
    (:browser)
    (:wasi)
    (t
     (let* ((pipe (el-process-pipe process))
            (read (if (or (eq (el-process-filter process) t)
                          (and pipe (eq (el-process-command process) t)))
                      "discard-on-exit" t))
            (event (js:invoke (el-process-handle process) "take"
                              (unless pipe read) (when pipe read))))
       (unless (eq (js:from-js event) js:+null+)
         (let ((text (js:from-js (js:property event "output"))))
           (cond ((stringp text) (el-process-decode process text
                                   (eq t (js:from-js (js:property event "fromError")))))
                 (pipe 0)
                 (t (let ((signal (js:from-js (js:property event "signal"))))
                      (values (el-from-js (js:property event "status"))
                              (when (stringp signal) signal)))))))))))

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
  ;; TARGET satisfies a targeted wait.
  (let (output)
    (dolist (process (if only (list target) (reverse *el-processes*)) output)
      (when (and (el-read-process-output process) (or (not target) (eq target process)))
        (setq output t)))))

(defun el-accept-process-output (&optional process seconds millisec just-this-one)
  (when process (el-check-process process))
  (when (and millisec (not (typep millisec 'fixnum))) (el-wrong-type "fixnump" millisec))
  (when (and millisec seconds (not (typep seconds 'fixnum))) (el-wrong-type "fixnump" seconds))
  (when (and seconds (not (realp seconds))) (el-wrong-type "numberp" seconds))
  (when (or (el-infinite-p seconds) (el-nan-p seconds)) (el-error "Invalid process timeout"))
  (let ((duration (cond (millisec (+ (or seconds 0) (/ millisec 1000)))
                        (seconds seconds) ((not process) 0)))
        (only (and process just-this-one))
        (acquired nil))
    (unwind-protect
         (eq t (el-wait-for-events duration
                 (lambda ()
                   (when process
                     (miricl-threads:without-interrupts
                       (let ((owner (el-process-owner process)))
                         (when (and owner (not (eq owner *el-thread*)))
                           (el-error "Process ~A is locked to another thread" (el-process-name process))))
                       (unless (el-process-waiter process)
                         (setf (el-process-waiter process) *el-thread* acquired t))))
                   (or (el-dispatch-process-output process only)
                       (and process (not (el-process-live-p process)) :closed)))
                 (integerp only)))
      (when acquired
        (setf (el-process-waiter process) nil)
        (el-process-wake)))))

(defun el-active-child (object)
  (let ((process (el-resolve-process object)))
    (unless (and (el-process-handle process) (el-process-pid process))
      (el-error "Process ~A is not running a program" (el-process-name process)))
    process))

(defun el-process-send-string (object string)
  (unless (el-string-p string) (el-wrong-type "stringp" string))
  (let* ((process (el-active-child object))
         (coding (el-coding-ending (or (el-process-encoding process) (el-intern "raw-text")) 0))
         (bytes (el-convert-string string coding t t))
         (state (el-process-control process "write" (el-string bytes))))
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
  (unless (el-process-control (el-active-child process) "end")
    (el-error "Process input is closed"))
  process)

;; Only signal processes belonging to this session. Pipes lack a
;; controlling terminal, so CURRENT-GROUP has no effect.
(defun el-send-process-signal (object signal)
  (unless (el-process-control (el-active-child object) "kill" signal)
    (el-error "Cannot send signal ~A to ~A" signal (print-elisp object)))
  object)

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
  (el-send-process-signal process signal)
  0)
(def-el "kill-process" (&optional process current-group)
  (declare (ignore current-group))
  (el-send-process-signal process "SIGKILL"))
(def-el "quit-process" (&optional process current-group)
  (declare (ignore current-group))
  (el-send-process-signal process "SIGQUIT"))

(defun el-stop-process (object stop)
  (let ((process (el-resolve-process object)))
    (if (el-process-pipe process)
        (progn
          (unless (el-process-live-p process) (el-error "Process is closed"))
          (setf (el-process-command process) stop
                (el-process-status process) (el-intern (if stop "stop" "open")))
          (el-process-wake))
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
  (el-intern (if (el-process-pipe (el-resolve-process process)) "pipe" "real")))
(def-el "process-status" (process)
  (let ((p (if (el-string-p process) (el-get-process process) (el-resolve-process process))))
    (and p (el-process-status p))))
(def-el "process-command" (process) (el-process-command (el-check-process process)))
(def-el "process-id" (process) (el-process-pid (el-check-process process)))
(def-el "process-exit-status" (process) (el-process-exit-status (el-check-process process)))
(def-el "process-thread" (process) (el-process-owner (el-check-process process)))
(def-el "set-process-thread" (process thread)
  (el-check-process process)
  (when thread (el-check-thread thread))
  (setf (el-process-thread process) thread)
  (el-process-wake)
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
    (el-process-wake)))
(def-el "process-sentinel" (process) (el-process-sentinel (el-check-process process)))
(def-el "set-process-sentinel" (process sentinel)
  (setf (el-process-sentinel (el-check-process process))
        (or sentinel (el-intern "internal-default-process-sentinel"))))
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
             (not (eq (el-process-status process) (el-intern "run"))))
    (funcall *el-process-output* process
             (format nil "~%Process ~A ~A" (el-process-name process) (el-string message)) nil)))
