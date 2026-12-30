;;;; Operate directly on the application's Var registry. Connections own
;;;; transports, servers own retained sessions, requests own their I/O.
(in-package #:miriclj.nrepl)

(defvar *servers* (make-hash-table :test 'eq))
(defvar *handlers* (dict))
(defvar *session-vars* nil)
(defvar *layout-installed* nil)
(unless *layout-installed*
  (defstruct server listener bindings thread closed peers (subscribers (list nil)) (sessions (dict)) (count 0) (bytes 0))
  (defstruct peer server socket reader writer closed
    (ready (miricl-threads:make-semaphore)) frames (bytes 0) jobs)
  (defstruct session id retained bindings out-limit closed current queue
    inspector subscription cider-state diagnostic debugger prompt test-results
    waiter input (index 0) (size 0) after-cr)
  (defstruct request peer fields session size handler query thread running cancelled interrupt)
  (defstruct prompt key input (ready (miricl-threads:make-semaphore)))
  (setf *layout-installed* t))

(defun register (op handler doc requires optional returns)
  (setf (gethash op *handlers*)
        (cons handler (dict "doc" doc "requires" requires "optional" optional "returns" returns))))

(defun field (request key &optional default)
  (gethash key (request-fields request) default))

(defun owner (request) (peer-server (request-peer request)))

(defun session-id-for (request)
  (if (request-session request) (session-id (request-session request)) (field request "session")))

(defun response-bytes (request response)
  (setf (gethash "session" response) (session-id-for request))
  (when (nth-value 1 (field request "id"))
    (setf (gethash "id" response) (field request "id")))
  (encode-message response))

(defun send-frame (peer bytes)
  ;; The writer owns complete, immutable frames. An evaluation can
  ;; therefore unwind or be interrupted without splitting a reply.
  (miricl-threads:without-interrupts
    (unless (peer-closed peer)
      (when (or (> (+ (peer-bytes peer) (length bytes)) (* 2 *frame-limit*))
                (>= (length (peer-frames peer)) 1024))
        (miricl-net:close-socket (peer-socket peer) :abort t)
        (error "nREPL client failed to drain its output."))
      (incf (peer-bytes peer) (length bytes))
      (setf (peer-frames peer) (nconc (peer-frames peer) (list bytes)))
      (miricl-threads:signal-semaphore (peer-ready peer)))))

(defun reply (request response)
  (unless (peer-closed (request-peer request))
    (send-frame (request-peer request) (response-bytes request response))))

(defun respond (request &rest fields)
  (reply request (apply #'dict fields)))

(defun done (request &rest status)
  (respond request "status" (append status '("done"))))

(defun failure (request reason &rest fields)
  (apply #'respond request "status" (list "error" reason "done") fields))

(defun dynamic-var (name)
  (miriclj::var-at (miriclj::qualified-name "clojure.core" name)))

(defun session-option (qualified &optional default)
  (let ((var (or (miriclj::find-var qualified)
                 (miriclj::define-var qualified
                   (miriclj::value-assoc nil (miriclj::keyword-value "dynamic") t) default))))
    (pushnew var *session-vars*)))

(defun qualified-var (name)
  (and (stringp name) (miriclj::namespace-separator name) (miriclj::find-var name)))

(defun initial-bindings ()
  ;; Capture the caller's dynamic environment while starting the server.
  ;; A new server starts with fresh history and its own I/O.
  (let ((history (mapcar #'dynamic-var '("*1" "*2" "*3")))
        (vars (append *session-vars*
                      (mapcar #'dynamic-var
                        '("*print-readably*" "*print-length*" "*print-level*" "*print-meta*"
                          "*print-namespace-maps*" "*print-dup*" "*flush-on-newline*" "*math-context*"
                          "*compiler-options*" "*assert*" "*e" "*ns*"))))
        (local (mapcar #'dynamic-var '("*in*" "*out*" "*err*" "*file*" "*source-path*" "*repl*"))))
    (loop for (var) in miriclj::*var-bindings*
          unless (or (member var local) (member var history)) do (pushnew var vars))
    (append (mapcar #'list history)
            (loop for var in vars collect (cons var (miriclj::var-value var))))))

(defun live-session-bindings (session)
  ;; A different session can remove the namespace between requests.
  ;; Return to user instead of silently adopting a new namespace of that name.
  (let* ((bindings (session-bindings session)) (cell (assoc (dynamic-var "*ns*") bindings))
         (ns (cdr cell)) (name (miriclj::named-value-text (miriclj::clj-namespace-name ns))))
    (unless (eq ns (gethash name miriclj::*namespaces*))
      (setf (cdr cell) (miriclj::intern-namespace "user")))
    bindings))

(defun session-name (session)
  (miriclj::namespace-binding-name (cdr (assoc (dynamic-var "*ns*") (live-session-bindings session)))))

(defun new-session (server fields &optional parent)
  (let ((bindings (copy-alist (if parent (session-bindings parent) (server-bindings server)))))
    (setf (cdr (assoc (dynamic-var "*ns*") bindings)) (miriclj::intern-namespace "user"))
    (make-session :id (miriclj::clj-uuid-text (funcall (miriclj::core-function "random-uuid")))
                  :cider-state (let ((client (gethash "client-name" fields)))
                                 (when (and parent (stringp client) (string-equal client "CIDER"))
                                   :initial))
                  :diagnostic (and parent (session-diagnostic parent))
                  :retained (and parent t) :bindings bindings
                  :out-limit (or (gethash "out-limit" fields)
                                 (and parent (session-out-limit parent)) 1024))))

(defun clone-session (request)
  (let ((sessions (server-sessions (owner request)))
        (copy (new-session (owner request) (request-fields request) (request-session request))))
    (unless (typep (session-out-limit copy) '(integer 1 65536)) (error "Invalid nREPL out-limit."))
    (if (miricl-threads:without-interrupts
          (when (and (not (server-closed (owner request))) (< (hash-table-count sessions) 64))
            (setf (gethash (session-id copy) sessions) copy)))
        (respond request "status" '("done") "new-session" (session-id copy))
        (failure request "clone-error" "message" "nREPL session limit reached."))))

(defun list-sessions (request)
  (let ((sessions (server-sessions (owner request))))
    (respond request "status" '("done") "sessions"
             (miricl-threads:without-interrupts
               (loop for key being the hash-keys of sessions collect key)))))

(defun runtime-version ()
  ;; Match clojure-version's default without calling a user-redefinable
  ;; function or reading session bindings on the transport reader.
  (let ((revision (lisp-implementation-version)))
    (dict "major" 0 "minor" 0 "incremental" 0
          "version-string" (format nil "0.0.0~@[-~A~]" revision))))

(defun describe-server (request)
  (let ((ops (dict)) (middleware nil) (verbose (field request "verbose?")))
    (maphash (lambda (name handler)
               (pushnew (string-downcase (symbol-name (car handler))) middleware :test #'equal)
               (setf (gethash name ops) (if verbose (cdr handler) (dict))))
             *handlers*)
    (respond request "status" '("done") "ops" ops "middleware" (sort middleware #'string<)
             "aux" (dict "current-ns" (session-name (request-session request)))
             "versions" (dict "nrepl" (wire-value *version*) "clojure" (runtime-version)))))

(register "describe" 'describe-server "Describe the operations available in this image."
          (dict) (dict "verbose?" "Include argument and result documentation.")
          (dict "ops" "Operation descriptors." "middleware" "Installed guest handlers."
                "versions" "Protocol versions." "aux" "Current namespace."))
(register "clone" 'clone-session "Create a retained session."
          (dict) (dict "session" "Session whose bindings to copy."
                       "client-name" "Client name." "client-version" "Client version.")
          (dict "new-session" "ID of the new session."))
(register "ls-sessions" 'list-sessions "List retained sessions."
          (dict) (dict) (dict "sessions" "Active session IDs."))

(defun dispatch (peer fields size)
  (let* ((name (gethash "op" fields)) (handler (gethash name *handlers*))
         (session (if (nth-value 1 (gethash "session" fields))
                      (gethash (gethash "session" fields) (server-sessions (peer-server peer)))
                      (new-session (peer-server peer) fields)))
         (request (make-request :peer peer :fields fields :session session :size size)))
    (cond ((null session) (failure request "unknown-session"))
          ((null handler) (failure request "unknown-op" "op" name))
          (t (handler-case (funcall (car handler) request)
               (error (condition)
                 (failure request (concatenate 'string name "-error")
                          "message" (princ-to-string condition))))))))
