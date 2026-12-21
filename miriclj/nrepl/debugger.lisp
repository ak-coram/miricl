;;;; CIDER holds one request open as the debugger event channel. Each stop
;;;; belongs to an evaluation on the same connection and retained session.
(in-package #:miriclj.nrepl)

(defvar *debug-run* nil)
(defvar *prompt-number* 0)
(defvar *debugger-installed* nil)
(unless *debugger-installed*
  (defstruct debug-run job channel text tags mode skips (lights 0) last-light-frame)
  (setf *debugger-installed* t))

(defun debug-channel (session peer)
  (let ((channel (session-debugger session)))
    (when (and channel (eq peer (request-peer channel))) channel)))

(defun drop-debugger (session)
  ;; Called with scheduling deferred. Never transfer a blocked evaluation
  ;; or its bindings to a replacement channel.
  (let ((channel (session-debugger session)))
    (when channel
      (setf (session-debugger session) nil)
      (when (session-prompt session) (cancel-job (session-current session)))
      (ignore-errors (done channel)))))

(defun init-debugger (request)
  (let ((session (request-session request)) (peer (request-peer request)) (id (field request "id")))
    (unless (or (integerp id) (and (stringp id) (<= 1 (length id) 1024)))
      (error "Expected a debugger request ID."))
    (miricl-threads:without-interrupts
      (unless (and (session-retained session) (not (peer-closed peer)) (not (session-closed session)))
        (error "A debugger requires a live retained session."))
      (when (and (session-debugger session) (not (debug-channel session peer)))
        (error "This session is already being debugged by another connection."))
      (drop-debugger session)
      (setf (request-fields request) (dict "id" id)
            (session-debugger session) request))))

(defun supply-debug-input (request)
  (let ((session (request-session request)) (key (field request "key")) (input (field request "input")))
    (unless (and (stringp key) (stringp input) (<= (length input) 65536))
      (error "Expected a debugger key and up to 65536 characters of input."))
    (miricl-threads:without-interrupts
      (let ((prompt (session-prompt session)))
        (unless (and prompt (debug-channel session (request-peer request))
                     (not (request-cancelled (session-current session)))
                     (equal key (prompt-key prompt)))
          (error "No matching debugger prompt on this connection and session."))
        ;; Claim it before waking the worker. A duplicate answer cannot
        ;; satisfy a second prompt, even if it arrives in the same packet.
        (setf (prompt-key prompt) nil (prompt-input prompt) input)
        (miricl-threads:signal-semaphore (prompt-ready prompt))))
    (done request)))

(register "cider/init-debugger" 'init-debugger "Subscribe to debugger events until replaced or closed."
          (dict "session" "Retained evaluation session." "id" "Debugger channel ID.") (dict)
          (dict "status" "need-debug-input, stack, eval-error, enlighten or done."))
(register "cider/debug-input" 'supply-debug-input "Answer a pending debugger prompt."
          (dict "key" "Prompt key." "input" "Command or requested expression.") (dict) (dict))

(defun start-debug-run (request code)
  (let ((channel (debug-channel (request-session request) (request-peer request))))
    (when channel (make-debug-run :job request :channel channel :text code))))

(defun live-debug-run-p (run)
  (let* ((job (debug-run-job run)) (session (request-session job)) (peer (request-peer job)))
    (and (eq (miricl-threads:current-thread) (request-thread job))
         (eq job (session-current session)) (request-running job) (not (request-cancelled job))
         (not (session-closed session)) (not (peer-closed peer))
         (eq (debug-channel session peer) (debug-run-channel run)))))

(defun current-debug-run ()
  (let ((run *debug-run*))
    (and run (not (eq (debug-run-mode run) :all)) (live-debug-run-p run) run)))

(defun debug-event (run message &optional prompt)
  ;; Rendering can yield. Recheck ownership before publishing a prompt and
  ;; enqueue the response in the same critical section.
  (let* ((channel (debug-run-channel run)) (bytes (response-bytes channel message)))
    (miricl-threads:without-interrupts
      (when (live-debug-run-p run)
        (when prompt (setf (session-prompt (request-session channel)) prompt))
        (send-frame (request-peer channel) bytes)
        t))))

(defun wait-for-debug-input (run message)
  (let* ((job (debug-run-job run)) (session (request-session job))
         (key (princ-to-string (miricl-threads:without-interrupts (incf *prompt-number*))))
         (prompt (make-prompt :key key)))
    (setf (gethash "key" message) key)
    (flush-output)
    (unwind-protect
         (when (debug-event run message prompt)
           (loop
             (let ((query (miricl-threads:without-interrupts
                            (when (prompt-input prompt) (return (prompt-input prompt)))
                            (find-if (lambda (item)
                                       (and (request-query item) (eq (request-peer job) (request-peer item))))
                                     (session-queue session)))))
               (if query (run-paused-query query)
                   (miricl-threads:wait-on-semaphore (prompt-ready prompt))))))
      (miricl-threads:without-interrupts
        (when (eq prompt (session-prompt session)) (setf (session-prompt session) nil))))))

(defparameter *debug-commands*
  '("next" "continue" "continue-all" "out" "here" "trace" "eval" "inject"
    "inspect" "inspect-prompt" "locals" "stacktrace" "quit"))

(defun debug-coordinate (node)
  (unless (and (member (miriclj::form-kind node) '(:vector :list))
               (<= (length (miriclj::form-value node)) 128))
    (error "Expected a debugger coordinate vector or list."))
  (loop for index in (miriclj::form-value node)
        unless (and (eq (miriclj::form-kind index) :literal)
                    (typep (miriclj::form-value index) '(unsigned-byte 30)))
          do (error "Expected non-negative debugger coordinate indices.")
        collect (miriclj::form-value index)))

(defun debug-code-source (input start expression)
  ;; A positioned node can name only the target of ^metadata, a selected
  ;; conditional branch or the body of a syntax quote. Read from the end
  ;; of :code in syntax mode to preserve the entire written expression.
  ;; A splice or computed key must not redirect us to a different form.
  (let ((reader (miriclj:make-source-reader input "<debugger command>" :syntax)))
    (setf (miriclj::source-reader-index reader) start)
    (let ((form (miriclj:read-form reader)))
      (unless (and form (eql (miriclj::form-start form) (miriclj::form-start expression))
                        (eql (miriclj::form-end form) (miriclj::form-end expression)))
        (error "Expected a single expression after :code.")))
    (subseq input start (miriclj::source-reader-index reader))))

(defun parse-debug-command (input)
  ;; Decode the envelope as syntax. Only :code is evaluated, from its exact
  ;; source slice. A Clojure string, nil and false are all valid expressions.
  (let* ((reader (miriclj:make-source-reader input "<debugger command>" :syntax))
         (node (miriclj:read-form reader))
         (fields (dict)) (command nil) (start nil) (code nil) (coord nil) (force nil))
    (unless (and node (null (miriclj:read-form reader)))
      (error "Expected one debugger command."))
    (if (eq (miriclj::form-kind node) :map)
        (loop for (key value) on (miriclj::form-value node) by #'cddr
              for name = (miriclj::form-value key) do
                (unless (and (eq (miriclj::form-kind key) :keyword)
                             (member name '("response" "code" "coord" "force?") :test #'equal)
                             (not (gethash name fields)))
                  (error "Invalid or duplicate debugger command option."))
                (when (equal name "code") (setf start (miriclj::form-end key)))
                (setf (gethash name fields) value))
        (setf (gethash "response" fields) node))
    (let ((op (gethash "response" fields)))
      (unless (and op (eq (miriclj::form-kind op) :keyword)
                   (member (miriclj::form-value op) *debug-commands* :test #'equal))
        (error "Unknown debugger command."))
      (setf command (miriclj::form-value op)))
    (let ((expr (gethash "code" fields)) (target (gethash "coord" fields))
          (flag (gethash "force?" fields)))
      (when expr
        (unless (member command '("eval" "inject" "inspect-prompt") :test #'equal)
          (error "This debugger command takes no expression."))
        (setf code (debug-code-source input start expr)))
      (cond ((equal command "here")
             (unless target (error "The :here command requires :coord."))
             (setf coord (debug-coordinate target)))
            (target (error "Only :here accepts a coordinate.")))
      ;; Uppercase CIDER shortcuts also add this flag to :continue-all
      ;; and :inspect-prompt, where it has no effect.
      (when flag
        (unless (and (eq (miriclj::form-kind flag) :literal)
                     (member (miriclj::form-value flag) '(t :false)))
          (error "Expected a boolean :force? option."))
        (setf force (eq t (miriclj::form-value flag)))))
    (values command code coord force)))

(defun coordinate-before-p (here target)
  ;; In evaluation order a parent follows all of its children.
  (loop while (and here target (= (car here) (car target))) do (pop here) (pop target))
  (and here (or (not target) (< (car here) (car target)))))

(defun skip-stop-p (run frames frame coord)
  ;; Use dynamic invocation identities. Recur stays in the same invocation,
  ;; while a recursive call or another invocation gets a fresh frame.
  (let ((skips (debug-run-skips run)))
    (when skips
      (setf skips (remove-if-not (lambda (skip) (member (car skip) frames)) skips)
            (debug-run-skips run) skips)
      (loop for skip in skips for (owner mode target force) = skip do
        (cond ((eq owner frame)
               (when (case mode
                       (:continue t)
                       (:out (and (> (length coord) (length target))
                                  (loop for index in target for next in coord always (= index next))))
                       (:here (coordinate-before-p coord target)))
                 (return t))
               (setf (debug-run-skips run) (remove skip skips)))
              (force (return t)))))))

(defun debug-preview (value)
  (miriclj::diagnostic-text (miriclj::debug-value-text value) 1024))

(defun debug-message (site)
  (destructuring-bind ((code ns file line column id) coord &rest info) site
    (declare (ignore info))
    (let ((message (dict "code" code "ns" ns "original-ns" ns "coor" coord
                         "line" line "column" column)))
      (when id (setf (gethash "original-id" message) id))
      (when (and (plusp (length file)) (char/= #\< (char file 0)))
        (setf (gethash "file" message) file))
      message)))

(defun debug-prompt (run site locals display inspector expression caught)
  (let ((message (debug-message site)))
    (setf (gethash "status" message) '("need-debug-input")
          (gethash "input-type" message) (if expression "expression" *debug-commands*)
          (gethash "debug-value" message) display
          (gethash "locals" message)
          (loop for (name . value) in locals repeat 128
                collect (list (miriclj::diagnostic-text (symbol-name name) 256) (debug-preview value))))
    (when inspector (setf (gethash "inspect" message) inspector))
    (when caught (setf (gethash "caught-msg" message) caught))
    (when expression
      (setf (gethash "prompt" message)
            (cond ((equal expression "inject") "Expression to inject: ")
                  ((equal expression "inspect-prompt") "Inspect value: ")
                  (t "Expression to evaluate: "))))
    (wait-for-debug-input run message)))

(defun debug-stack (run site frame)
  (destructuring-bind (code ns file line column id) (first site)
    (declare (ignore code id))
    (let* ((stack (loop for call in (miriclj::captured-calls)
                        collect (cider-frame (getf call :name) ns (getf call :site))))
           (top (unless stack
                  (cider-frame (fourth (miricl-debugger:frame-form frame)) ns
                               (list :source file :line line :column column)))))
      (debug-event run
        (dict "status" '("stack")
              "causes" (list (dict "class" "Breakpoint" "message" "Clojure call stack"
                                   "stacktrace" (or stack (list top)))))))))

(defun debug-failure (run condition diagnostic)
  (let ((cause (cider-cause condition diagnostic miriclj::*current-namespace*)))
    (debug-event run (dict "status" '("eval-error") "caught-msg" (gethash "message" cause)
                           "causes" (list cause)))))

(defun inspect-locals (locals)
  (miriclj::make-data :map
    (loop for (name . value) in locals
          append (list (miriclj::%name :symbol (symbol-name name)) value))))

(defun debug-commands (run site frame value caught)
  (let ((locals (miriclj::clojure-frame-locals frame)) (display (debug-preview value))
        (inspector nil) (expression nil))
    (loop
      (let ((input (debug-prompt run site locals display inspector expression caught)))
        (unless input (return value))
        (setf inspector nil)
        (attempt
          (lambda ()
            (multiple-value-bind (command code coord force)
                (if expression (values (prog1 expression (setf expression nil)) input)
                    (parse-debug-command input))
              (cond
                ((equal command "next") (return-from debug-commands value))
                ((equal command "quit")
                 (setf (debug-run-mode run) :all)
                 (respond (debug-run-job run) "value" "QUIT")
                 (throw run nil))
                ((member command '("continue-all" "trace") :test #'equal)
                 (setf (debug-run-mode run) (if (equal command "trace") :trace :all))
                 (return-from debug-commands value))
                ((member command '("continue" "out" "here") :test #'equal)
                 (push (cond ((equal command "out") (list frame :out (butlast (second site)) force))
                             ((equal command "here") (list frame :here coord force))
                             (t (list frame :continue nil nil)))
                       (debug-run-skips run))
                 (return-from debug-commands value))
                ((equal command "stacktrace") (debug-stack run site frame))
                ((member command '("locals" "inspect") :test #'equal)
                 (setf inspector
                       (gethash "value" (inspect-result (debug-run-job run)
                                            (if (equal command "locals") (inspect-locals locals) value)))))
                ((not code) (setf expression command))
                (t (let ((result (miriclj::eval-debug-expression code locals)))
                     (cond ((equal command "inject") (return-from debug-commands result))
                           ((equal command "eval") (setf display (debug-preview result)))
                           (t (setf inspector
                                    (gethash "value" (inspect-result (debug-run-job run) result))))))))))
          (lambda (condition diagnostic) (debug-failure run condition diagnostic)))))))

(defun debug-light (run site frame value)
  ;; A tight loop must not fill an unbounded queue of display updates.
  (when (<= (incf (debug-run-lights run)) 256)
    (let ((message (debug-message site)))
      ;; CIDER locates file-backed overlays by line and column. Avoid
      ;; sending a potentially large source form once for every expression.
      (when (gethash "file" message) (remhash "code" message))
      (setf (gethash "status" message) '("enlighten")
            (gethash "debug-value" message) (miriclj::diagnostic-text (debug-preview value) 80))
      (unless (eq frame (debug-run-last-light-frame run))
        (setf (gethash "erase-previous" message) "true" (debug-run-last-light-frame run) frame))
      (debug-event run message))))

(defun debug-result (site value &optional owner)
  ;; Installed functions hold only their source site. They can safely run
  ;; later outside nREPL, in another session or in a conveyed binding.
  (let ((run (current-debug-run)))
    (when run
      (let* ((*debug-run* nil) (miriclj::*code-tag-hook* nil) (miriclj::*debug-expression-hook* nil)
             (frames (miricl-debugger:frames))
             (frame (or owner (find-if #'miriclj::clojure-frame-frontend frames))))
        (when (and frame (not (skip-stop-p run frames frame (second site))))
          (cond ((eq (third site) :light) (debug-light run site frame value))
                ((eq (debug-run-mode run) :trace)
                 (format t "~A => ~A~%" (fourth site) (debug-preview value)))
                (t
                 (return-from debug-result
                   (miriclj::call-with-var-bindings
                     (list (cons (dynamic-var "*ns*") (miriclj::intern-namespace (second (first site)))))
                     (lambda ()
                       (debug-commands run site frame value
                         (when owner
                           (miriclj::diagnostic-text
                             (or (ignore-errors (princ-to-string value)) "Exception") 1024))))))))))))
  value)

(defun debug-protected (site thunk)
  ;; A condition can originate deep inside the call. Evaluate commands
  ;; with the marked expression's lexical environment. Continuing lets
  ;; normal handlers see the original condition, including its restarts.
  (let ((owner (when (current-debug-run)
                 (find-if #'miriclj::clojure-frame-frontend (miricl-debugger:frames)))))
    (if owner
        (handler-bind
            ((error (lambda (condition)
                      (let ((value (debug-result site condition owner)))
                        (unless (eq value condition) (return-from debug-protected value))))))
          (funcall thunk))
        (funcall thunk))))
