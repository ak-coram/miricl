;;;; A conveyed binding can outlive its request. Detach the request itself
;;;; on completion. Late writes must never reach another evaluation.
(in-package #:miriclj.nrepl)

(defun wake-input (session)
  (when (session-waiter session)
    (miricl-threads:signal-semaphore (session-waiter session))
    (setf (session-waiter session) nil)))

(defun supply-input (request)
  (let* ((session (request-session request)) (text (field request "stdin"))
         (chunk (and (stringp text) (plusp (length text)) text)))
    (unless (or (null text) (stringp text)) (error "stdin must be text or an empty list."))
    (miricl-threads:without-interrupts
      (when (or (> (+ (session-size session) (length chunk)) 1048576)
                (>= (length (session-input session)) 1024))
        (error "nREPL input queue full."))
      (setf (session-input session) (nconc (session-input session) (list chunk)))
      (incf (session-size session) (length chunk))
      (wake-input session))
    (done request)))

(register "stdin" 'supply-input "Supply text to a session reader."
          (dict "stdin" "Text or empty input for EOF.") (dict)
          (dict "status" "need-input is sent to the waiting evaluation."))

(defun take-input (session)
  ;; An EOF marker terminates a single read. Treat CRLF as one delimiter
  ;; even if the two characters arrive in different requests.
  (loop while (session-input session) do
    (let ((text (first (session-input session))) (cr (session-after-cr session)))
      (setf (session-after-cr session) nil)
      (unless text (pop (session-input session)) (return :eof))
      (let ((c (char text (session-index session))))
        (decf (session-size session))
        (when (= (incf (session-index session)) (length text))
          (pop (session-input session))
          (setf (session-index session) 0))
        (cond ((char= c #\Return) (setf (session-after-cr session) t) (return #\Newline))
              ((not (and cr (char= c #\Newline))) (return c)))))))

(defvar *streams-installed* nil)
(unless *streams-installed*
  (defclass input-stream (miricl-gray:fundamental-character-input-stream)
    ((request :initarg :request :accessor stream-request)))

  (defmethod miricl-gray:stream-read-char ((stream input-stream))
    (loop
      (let ((waiter nil))
        ;; Register before sending need-input. An early stdin or disconnect
        ;; then has a waiter to wake even before this thread parks.
        (miricl-threads:without-interrupts
          (let ((request (stream-request stream)))
            (unless request (return-from miricl-gray:stream-read-char :eof))
            (let* ((session (request-session request)) (c (take-input session)))
              (when c (return-from miricl-gray:stream-read-char c))
              (when (session-waiter session) (error "Another reader is waiting for stdin."))
              (setf waiter (miricl-threads:make-semaphore) (session-waiter session) waiter)
              (respond request "status" '("need-input")))))
        (miricl-threads:wait-on-semaphore waiter))))

  (defclass layout-stream (miricl-gray:fundamental-character-output-stream)
    ((events :initarg :events :reader layout-events)))

  (defmethod miricl-gray:stream-line-column ((stream layout-stream))
    (funcall (layout-events stream) :column))

  (defmethod miricl-gray:stream-write-char ((stream layout-stream) character)
    (funcall (layout-events stream) character)
    character)

  (defclass reply-stream (miricl-gray:fundamental-character-output-stream)
    ((request :initarg :request :accessor stream-request)
     (subscribers :initarg :subscribers :initform nil :reader output-subscribers)
     (generation :initform nil :accessor output-generation)
     (key :initarg :key :reader stream-key)
     (buffer :initform (make-string-output-stream) :reader output-buffer)
     (used :initform 0 :accessor output-used)
     (column :initform 0 :accessor output-column)
     (remaining :initarg :quota :initform nil :accessor output-remaining)
     (limit :initarg :limit :reader output-limit)))

  (defmethod miricl-gray:stream-line-column ((stream reply-stream))
    (output-column stream))

  (defmethod miricl-gray:stream-finish-output ((stream reply-stream))
    (miricl-threads:without-interrupts
      (let ((request (stream-request stream)))
        (when (and (output-limit stream) (plusp (output-used stream)))
          (setf (output-used stream) 0)
          (let ((text (get-output-stream-string (output-buffer stream))))
            (if request (respond request (stream-key stream) text)
                (when (eq (output-generation stream) (cdr (output-subscribers stream)))
                  (dolist (target (car (output-subscribers stream)))
                    (ignore-errors (respond target (stream-key stream) text)))))))))
    nil)

  (defmethod miricl-gray:stream-force-output ((stream reply-stream))
    (miricl-gray:stream-finish-output stream))

  (defmethod miricl-gray:stream-write-char ((stream reply-stream) character)
    (miricl-threads:without-interrupts
      (when (or (stream-request stream) (car (output-subscribers stream)))
        (let ((size (miricl-utf8:width character)) (limit (output-limit stream)))
          ;; A partial line from an older subscription must never be
          ;; delivered to a newly attached client.
          (unless (or (stream-request stream)
                      (eq (output-generation stream) (cdr (output-subscribers stream))))
            (get-output-stream-string (output-buffer stream))
            (setf (output-used stream) 0 (output-column stream) 0
                  (output-generation stream) (cdr (output-subscribers stream))))
          ;; Stop realization at the first whole scalar that doesn't fit.
          (when (and (output-remaining stream) (minusp (decf (output-remaining stream) size)))
            (throw stream :truncated))
          (when (and limit (> (+ (output-used stream) size) limit))
            (miricl-gray:stream-finish-output stream))
          (write-char character (output-buffer stream))
          (incf (output-used stream) size)
          (if (char= character #\Newline) (setf (output-column stream) 0)
              (incf (output-column stream)))
          (when (and limit (or (>= (output-used stream) limit)
                               (and (not (stream-request stream)) (char= character #\Newline))))
            (miricl-gray:stream-finish-output stream)))))
    character)

  (setf *streams-installed* t))

(defun make-output (request key)
  (let* ((default (session-out-limit (request-session request)))
         (limit (field request "out-limit" default)))
    (unless (typep limit '(integer 1 65536)) (error "Invalid nREPL out-limit."))
    (make-instance 'reply-stream :request request :key key :limit limit
                   :subscribers (server-subscribers (owner request)))))

(defun flush-output ()
  (miricl-gray:stream-finish-output *error-output*)
  (miricl-gray:stream-finish-output *standard-output*))

(defun with-session (request function)
  (let* ((session (request-session request)) (bindings (copy-alist (live-session-bindings session)))
         (load-p (equal "load-file" (field request "op")))
         (namespace (cond (load-p (session-name session))
                          ((equal "eval" (field request "op")) (field request "ns"))))
         (file (or (field request (if load-p "file-path" "file")) (field request "file-name")))
         (*standard-input* (make-instance 'input-stream :request request))
         (*standard-output* (make-output request "out"))
         (*error-output* (make-output request "err"))
         (local (list* (cons (dynamic-var "*repl*") t)
                       (cons (dynamic-var "*in*") *standard-input*)
                       (cons (dynamic-var "*out*") *standard-output*)
                       (cons (dynamic-var "*err*") *error-output*)
                       (miriclj::source-file-bindings file))))
    (when namespace
      (push (cons (dynamic-var "*ns*") (gethash namespace miriclj::*namespaces*)) local))
    (unwind-protect
         (prog1 (miriclj::call-with-var-bindings (append local bindings) function)
           ;; A nested query must not commit a stale copy over a paused job.
           (when (and (eq request (session-current session)) (not (request-cancelled request)))
             (setf (session-bindings session) bindings)))
      ;; Finish and detach together. A future writing between these two
      ;; steps would otherwise lose its last partial line.
      (miricl-threads:without-interrupts
        (unwind-protect (flush-output)
          (setf (stream-request *standard-input*) nil
                (stream-request *standard-output*) nil (stream-request *error-output*) nil)
          (wake-input session))))))
