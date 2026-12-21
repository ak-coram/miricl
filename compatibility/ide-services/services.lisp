;;;; Optional same-heap services shared by editor and IDE protocol adapters.
(defpackage #:miricl-ide-services
  (:use #:cl)
  (:export #:*call-with-references* #:make-session #:session-package #:session-readtable #:session-live-p
           #:session-worker-alive-p #:join-session-worker #:close-session #:submit #:cancel #:result
           #:forget-result #:request-id #:request-state #:request-values
           #:request-output #:request-printed-values #:request-condition #:request-diagnostics
           #:request-package #:request-start-package #:request-compilation #:request-operation
           #:session-breakpoint #:debug-command #:request-stop #:request-debugger
           #:request-cancelled #:input-unavailable #:debugger-unavailable))
(in-package #:miricl-ide-services)

(defvar *call-with-references* #'funcall
  "Function that calls a request thunk, optionally recording editor cross-references.")

(defconstant +source-limit+ 1048576)
(defconstant +output-limit+ 65536)
(defconstant +queue-limit+ 32)
(defconstant +result-limit+ 128)
(defconstant +diagnostic-limit+ 16)
(defconstant +form-spine-limit+ 65536)

(define-condition request-cancelled (error) () (:report "The Lisp request was cancelled."))
(define-condition input-unavailable (stream-error) ()
  (:report "Interactive input is unavailable in this local Lisp session."))
(define-condition debugger-unavailable (error)
  ((description :initarg :description :reader debugger-description))
  (:report (lambda (condition stream)
             (format stream "The local debugger UI is unavailable: ~A"
                     (debugger-description condition)))))

(setf (documentation 'request-cancelled 'type) "Cancellation interrupted an editor request."
      (documentation 'input-unavailable 'type) "An editor request tried to read input from a noninteractive session."
      (documentation 'debugger-unavailable 'type) "The local session could not present an interactive debugger stop.")

(defclass capture-stream (miricl-gray:fundamental-character-output-stream)
  ((text :initform (make-array 128 :element-type 'character :adjustable t :fill-pointer 0)
         :reader capture-text)
   (limit :initarg :limit :initform +output-limit+ :reader capture-limit)
   (truncated :initform nil :accessor capture-truncated)
   (column :initform 0 :accessor capture-column)))
(defmethod miricl-gray:stream-write-char ((stream capture-stream) character)
  (if (< (length (capture-text stream)) (capture-limit stream))
      (vector-push-extend character (capture-text stream))
      (setf (capture-truncated stream) t))
  (setf (capture-column stream) (if (char= character #\Newline) 0
                                  (1+ (capture-column stream))))
  character)
(defmethod miricl-gray:stream-line-column ((stream capture-stream)) (capture-column stream))
(defclass unavailable-input (miricl-gray:fundamental-character-input-stream) ())
(defmethod miricl-gray:stream-read-char ((stream unavailable-input))
  (error 'input-unavailable :stream stream))

(defun captured-string (stream)
  (if (capture-truncated stream)
      (concatenate 'string (capture-text stream) (format nil "~%; [output truncated]~%"))
      (copy-seq (capture-text stream))))
(defun describe-safely (object &optional (limit 2048))
  ;; Length/depth and retained characters are bounded. Custom printers may do
  ;; arbitrary work; these controls do not bound their execution time.
  (handler-case
      (let ((*print-readably* nil) (*print-circle* t) (*print-level* 4) (*print-length* 12)
            (out (make-instance 'capture-stream :limit limit)))
        (princ object out) (captured-string out))
    (request-cancelled (condition) (error condition))
    (serious-condition () "<diagnostic printing failed>")))
(defun checked-package (designator)
  (unless (typep designator '(or string symbol package))
    (error 'type-error :datum designator :expected-type '(or string symbol package)))
  (or (find-package designator) (error "Unknown Lisp package ~A." (describe-safely designator))))

(defstruct (session (:constructor %make-session))
  package readtable (live-p t) worker worker-retiring-p current (queue nil) (next-id 0)
  (results nil) (history (make-list 9)) compile-evaluations notification-error breakpoints)
(defstruct (request (:constructor %make-request))
  session id operation source context package start-package callback observer history-p
  query debugger stop command wakeup
  (state :queued) (values nil) (output "") (printed-values "") condition
  compilation diagnostics compiler-notes (cancel-p nil))

(setf (documentation 'session-package 'function) "Return the default package for subsequent requests in SESSION."
      (documentation 'session-readtable 'function) "Return the session's private readtable."
      (documentation 'session-live-p 'function) "Return true if SESSION still accepts submissions."
      (documentation 'request-id 'function) "Return the identifier assigned within the submitting session."
      (documentation 'request-state 'function) "Return the current queue, execution or completion state."
      (documentation 'request-values 'function) "Return the list of live values produced by the request."
      (documentation 'request-output 'function) "Return the bounded output captured during the request."
      (documentation 'request-printed-values 'function) "Return the evaluation results formatted for display."
      (documentation 'request-condition 'function) "Return the condition that ended the request, or NIL."
      (documentation 'request-diagnostics 'function) "Return the diagnostic reports retained for the request."
      (documentation 'request-package 'function) "Return the request's package, updated on completion."
      (documentation 'request-start-package 'function) "Return the package name at the start of execution."
      (documentation 'request-compilation 'function) "Return compilation and loading details for a compile request."
      (documentation 'request-operation 'function) "Return the operation keyword passed to SUBMIT."
      (documentation 'request-stop 'function) "Return the current debugger stop, or NIL when none is waiting."
      (documentation 'request-debugger 'function) "Return the debugger callback supplied for this request.")

(defun make-session (&key (package "CL-USER") (readtable *readtable*))
  "Create a local editor session in PACKAGE with a copy of READTABLE and its own evaluation history."
  (check-type readtable readtable)
  (%make-session :package (checked-package package) :readtable (copy-readtable readtable)
                 :compile-evaluations miricl-compiler:*compile-evaluations*))
(defun session-worker-alive-p (session)
  "Return true while the session's worker thread is alive."
  (check-type session session)
  (miricl-threads:without-interrupts
    (let ((worker (session-worker session)))
      (cond ((null worker) nil)
            ((miricl-threads:thread-alive-p worker) t)
            (t (setf (session-worker session) nil) nil)))))
(defun join-session-worker (session)
  "Join the current worker, including its cleanup. Close SESSION first to prevent new submissions."
  (check-type session session)
  (let ((worker (session-worker session)))
    (when worker (miricl-threads:join-thread worker)))
  (values))
(defun result (session id)
  "Return the completed request retained under ID, or NIL if no result is available."
  (check-type session session) (check-type id (integer 1 *))
  (cdr (assoc id (session-results session))))
(defun forget-result (session id)
  "Remove the retained request with this ID from SESSION."
  (check-type session session) (check-type id (integer 1 *))
  (setf (session-results session) (delete id (session-results session) :key #'car))
  (values))
(defun retain-result (session request)
  (push (cons (request-id request) request) (session-results session))
  (when (> (length (session-results session)) +result-limit+)
    (setf (cdr (nthcdr (1- +result-limit+) (session-results session))) nil)))

(defun publish-diagnostic (request report condition &optional secondary-p)
  ;; The dynamically visible observer may be called directly from a request.
  ;; Check the record, copy it before invoking user code, and never expose
  ;; the copy held by the service to an observer. Reserve the final slot for
  ;; the principal failure even after a burst of displayed warnings.
  (when (and (eq (request-state request) :running)
             (not (request-cancel-p request)))
    (let ((reports (request-diagnostics request)))
      (when (and secondary-p (>= (length reports) (1- +diagnostic-limit+)))
        (setf (getf (car (last reports)) :truncated) t)
        (return-from publish-diagnostic nil))
      (let ((copy (miricl-debugger:copy-diagnostic report (if secondary-p 2048 32768))))
        (when (and copy (or (not secondary-p) (member (getf copy :severity) '(:warning :note))))
          (setf (request-diagnostics request) (nconc reports (list copy)))
          (when (request-observer request)
            (let ((miricl-debugger:*diagnostic-observer* nil))
              (handler-case
                  (funcall (request-observer request) (miricl-debugger:copy-diagnostic copy) condition)
                (request-cancelled (c) (error c))
                (serious-condition () nil))))
          copy)))))

(defun session-breakpoint (session name enabled)
  "Enable or disable a function breakpoint for subsequent debug evaluations."
  (check-type session session)
  (check-type name symbol)
  (miricl-threads:without-interrupts
    (unless (session-live-p session) (error "The local Lisp session is closed."))
    (if enabled
        (pushnew name (session-breakpoints session))
        (setf (session-breakpoints session) (remove name (session-breakpoints session)))))
  name)

(defun debug-command (request stop operation &optional argument source)
  "Answer a live debugger stop once. Run the command on the suspended worker."
  (check-type request request)
  (unless (member operation '(:abort :continue :select :eval :restart :into :over :out))
    (error "Unknown debugger action."))
  (when (member operation '(:select :restart)) (check-type argument (integer 0 *)))
  (when (or source (eq operation :eval))
    (check-type source string)
    (when (> (length source) +source-limit+) (error "Debugger input too long.")))
  (let ((command (list operation argument (and source (copy-seq source)))))
    (miricl-threads:without-interrupts
      (unless (and stop (eq stop (request-stop request)) (not (request-cancel-p request)))
        (error "This debugger stop has expired."))
      (setf (request-stop request) nil (request-command request) command)
      (miricl-threads:signal-semaphore (request-wakeup request)))))

(defun evaluate-in-stop (frame source)
  (unless frame (error "This frame has no live lexical environment."))
  (let* ((out (make-instance 'capture-stream :limit 4096))
         (*standard-output* out) (*error-output* out) (*trace-output* out)
         (values (miricl-debugger::%frame-input frame source :eval)))
    (fresh-line out)
    (format out "~{~A~^, ~}" (or values '("; No value")))
    (captured-string out)))

(defun pause-request (request condition)
  ;; Do not send live frames, conditions or restart objects to the editor.
  ;; The same saved depth maps lexical environments and native call sites.
  (let* ((stack miricl-debugger::*stopped-stack*)
         (frames (miricl-debugger:frames))
         (sites (miricl-debugger::%frames t))
         (live (loop for index below (length sites)
                     collect (find (- (car stack) index) frames
                                   :key (lambda (frame) (svref frame 5)))))
         (index (or (position-if #'identity live) 0))
         (restarts (compute-restarts condition))
         (step-p (typep condition 'miricl-debugger::step-condition))
         (message (describe-safely condition))
         (choices (mapcar (lambda (r) (describe-safely r 256)) restarts))
         (reply nil)
         ;; A BREAK in a frame expression must not hand the session worker
         ;; to the host's default debugger or replace the suspended stop.
         (miricl-debugger:*invoke-debugger-hook*
           (lambda (nested hook)
             (declare (ignore hook))
             (error "Nested debugger: ~A" (describe-safely nested)))))
    (setf (request-wakeup request) (miricl-threads:make-semaphore))
    (unwind-protect
         (loop
           (when (request-cancel-p request) (error 'request-cancelled))
           (let* ((frame (nth index live))
                  (stop (list :message message :frames sites :index index :restarts choices
                              :step step-p :reply reply
                              :form (and frame (describe-safely (miricl-debugger:frame-form frame)))
                              :locals (when frame
                                        (loop for pair in (miricl-debugger:frame-locals frame)
                                              repeat 64 collect
                                              (cons (describe-safely (car pair) 128)
                                                    (describe-safely (cdr pair) 512)))))))
             (setf (request-stop request) stop)
             (funcall (request-debugger request) request stop)
             (miricl-threads:wait-on-semaphore (request-wakeup request))
             (destructuring-bind (op number source) (request-command request)
               (setf reply nil)
               (handler-case
                   (case op
                     (:abort (return))
                     (:select
                      (unless (< number (length sites)) (error "Unknown frame."))
                      (setf index number))
                     (:eval (setf reply (evaluate-in-stop frame source)))
                     (:restart
                      (unless (< number (length restarts)) (error "Unknown restart."))
                      (apply #'invoke-restart (nth number restarts)
                             (when source (miricl-debugger::%frame-input frame source :restart))))
                     (:continue (invoke-restart 'continue))
                     ((:into :over :out)
                      (unless (and frame step-p) (error "Select a live frame at a step or breakpoint."))
                      (miricl-debugger::%step op frame)
                      (invoke-restart 'continue)))
                 (request-cancelled (c) (error c))
                 (error (c) (setf reply (describe-safely c)))))))
      (setf (request-stop request) nil (request-command request) nil (request-wakeup request) nil))))

(defun stopped-diagnostic (condition phase)
  ;; For an interpreted atomic form or a nested load, the first mapped
  ;; operation may belong to the service outside the evaluation boundary.
  ;; Use the saved reader occurrence in that case, keeping the full trace.
  (let* ((report (miricl-debugger:condition-diagnostic condition
                   :phase phase :provisional t :saved t))
         (site (car (getf report :related))))
    (when (and (eq (getf report :phase) :eval) (getf site :start)
               (equal "called from" (getf site :label))
               (loop for pair in (cdr miricl-debugger::*stopped-stack*)
                     until (cdr pair) thereis (member (car pair) '(eval load compile-file))))
      (remf site :label)
      (setf (getf report :primary) site
            (getf report :related) (cdr (getf report :related))))
    report))

(defun escaping-condition (function &optional phase request)
  ;; A HANDLER-CASE for SERIOUS-CONDITION would also intercept a returning
  ;; (SIGNAL 'ERROR). Decline every notification and leave only on debugger
  ;; entry. Preserve the active site there, but defer the report until the
  ;; transfer has survived user cleanup forms. A successful call returns NIL.
  (let ((tag (list nil)) (notified nil))
    (catch tag
      (let ((miricl-debugger:*invoke-debugger-hook*
              (lambda (condition hook)
                (declare (ignore hook))
                (when (and request (request-debugger request) (not (request-cancel-p request)))
                  (pause-request request condition))
                (unless (or (null phase) (and request (request-debugger request)) (eq condition notified))
                  ;; INVOKE-DEBUGGER without a preceding notification.
                  (setf condition (make-condition 'debugger-unavailable
                                    :description (describe-safely condition))))
                (throw tag
                  (values condition
                          (when phase
                            (handler-case
                                (stopped-diagnostic condition (funcall phase))
                              (request-cancelled (c) (error c))
                              (serious-condition () nil))))))))
        (handler-bind ((condition (lambda (c) (setf notified c))))
          (funcall function))
        nil))))

(defun publish-failure (request condition provisional)
  (publish-diagnostic request
    (if provisional (miricl-debugger:complete-diagnostic provisional condition)
        (miricl-debugger:condition-diagnostic condition))
    condition))

(defun print-values (values request)
  (let ((*print-readably* nil) (*print-circle* t) (*print-level* 6) (*print-length* 32)
        (out (make-instance 'capture-stream)))
    (multiple-value-bind (condition report)
        (escaping-condition
         (lambda ()
           (if values
               (loop for tail on values do (prin1 (car tail) out)
                     (when (cdr tail) (terpri out)))
               (write-string "; No value" out)))
         (lambda () :display))
      (when condition
        (publish-failure request condition report)
        (write-string "<value printing failed>" out)))
    (captured-string out)))

(defmacro with-request-input ((stream request) &body body)
  (let ((context (gensym)) (text (gensym)))
    `(let ((,context (request-context ,request)) (,text (request-source ,request)))
       (with-input-from-string (,stream ,text)
         (miricl-debugger:with-diagnostic-input
             (,stream :text ,text :source (getf ,context :source) :revision (getf ,context :revision)
                      :start (getf ,context :start) :line (getf ,context :line)
                      :column (getf ,context :column) :operation (getf ,context :operation))
           ,@body)))))

(defun read-query-form (stream)
  ;; The second READ enforces exactly one form before expansion. Both READs
  ;; retain normal target reader effects, including #. and custom readers.
  (let* ((eof (list nil)) (form (read stream nil eof)))
    (when (eq form eof) (error "Macroexpansion requires one Lisp form."))
    (let ((origin (miricl-debugger::%origin form nil)))
      (unless (eq eof (read stream nil eof))
        (error "Macroexpansion accepts exactly one Lisp form; trailing input remains."))
      (values form origin))))
(defun check-query-form-spine (form)
  ;; Only the outer call spine is traversed. Arguments are opaque: quoted or
  ;; shared/circular data does not become executable syntax by being an argument.
  (when (consp form)
    (let ((slow form) (fast form))
      (loop repeat +form-spine-limit+
            do (when (null fast) (return-from check-query-form-spine form))
               (unless (consp fast) (error "Macroexpansion form has a dotted call spine."))
               (setf fast (cdr fast))
               (when (null fast) (return-from check-query-form-spine form))
               (unless (consp fast) (error "Macroexpansion form has a dotted call spine."))
               (setf fast (cdr fast) slow (cdr slow))
               (when (eq slow fast) (error "Macroexpansion form has a circular call spine."))
            finally (error "Macroexpansion call spine exceeds the validation work limit."))))
  form)
(defun query-failure-description (report phase source)
  ;; Preserve the query stage in addition to the phase of a nested failure.
  ;; The condition's :REPORT has already supplied the detached message.
  (concatenate 'string
               (case phase
                 (:read "Macroexpansion reader failed")
                 (:validate "Macroexpansion input validation failed")
                 (:display "Macroexpansion display failed")
                 (otherwise "Macroexpansion failed"))
               " — " report
               (if (and source (eq phase :read) miricl-debugger:*diagnostic-excerpts*)
                   (concatenate 'string "; source prefix: "
                                (miricl-debugger::%plain (subseq source 0 (min 160 (length source)))))
                   "")))
(defun print-expansion (expansion)
  ;; Unlike the listener formatter, an error here is a query presentation error.
  ;; The caller has already retained the actual computed values.
  (let ((*print-readably* nil) (*print-circle* t) (*print-level* 6) (*print-length* 32)
        (*print-pretty* nil) (out (make-instance 'capture-stream)))
    (prin1 expansion out)
    (captured-string out)))

(defun evaluate-source (request finish)
  (with-request-input (stream request)
    (let ((eof (list nil)) (last-form nil) (origin nil) (values nil))
      (loop for form = (read stream nil eof) until (eq form eof)
            do (setf last-form form origin (miricl-debugger::%origin form nil)
                     values (multiple-value-list (eval form)))
               (finish-output))
      ;; Match Micros' request-level history: a failing later form leaves the
      ;; previous completed request's history intact.
      (when (request-history-p request)
        (setf *** ** ** * * (first values)
              /// // // / / values +++ ++ ++ + + last-form))
      ;; Result printing belongs to the last submitted form. The trailing
      ;; EOF check has already advanced the actual reader past it.
      (let ((miricl-debugger::*origin* origin))
        (funcall finish values)))))
(defun compile-source (request)
  (let* ((stem (format nil "/tmp/miricl-ide-~A-~D" (symbol-name (gensym)) (request-id request)))
         (source (concatenate 'string stem ".lisp"))
         (output (concatenate 'string stem ".fasl"))
         (paths nil))
    (setf (request-compilation request) (list :aborted t :loaded nil))
    (unwind-protect
         (progn
           (ensure-directories-exist source)
           (when (or (probe-file source) (probe-file output))
             (error "Local compilation scratch path already exists."))
           (with-open-file (stream source :direction :output :if-exists :error)
             (push source paths) (write-string (request-source request) stream))
           ;; Both paths are reserved while this single cooperative request runs.
           (push output paths)
           ;; Only the matching compiler input may borrow the editor's
           ;; identity. Nested inputs and ordinary pathname bindings stay real.
           (multiple-value-bind (pathname warnings failure)
               (let ((miricl-debugger:*diagnostic-context*
                       (list* :path source :text (request-source request) (request-context request))))
                 (compile-file source :output-file output :verbose nil :print nil))
             (setf (request-compilation request)
                   (list :pathname (and pathname (namestring pathname))
                         :warnings warnings :failure failure :loaded nil))
             (when (or failure (null pathname)) (error "Compilation failed."))
             (let ((loaded (load pathname :verbose nil :print nil)))
               (setf (getf (request-compilation request) :loaded) loaded)
               (unless loaded (error "The compiled file was not loaded."))
               (list loaded))))
      (dolist (path paths) (when (probe-file path) (delete-file path))))))

(defun run-operation (request)
  (let ((phase nil))
    (multiple-value-bind (condition provisional)
        (escaping-condition
         (lambda ()
           (when (request-cancel-p request) (error 'request-cancelled))
           ;; A queued package can have been deleted. Validate before copying
           ;; its name or invoking any user reader, hook, macro or printer.
           (unless (and (package-name *package*)
                        (eq *package* (find-package (package-name *package*))))
             (error "The request's Lisp package was deleted."))
           (check-type *readtable* readtable)
           (setf (request-start-package request) (copy-seq (package-name *package*)))
           (flet ((finish (values)
                    ;; Keep :RUNNING through user printers. A failing
                    ;; expansion printer must not erase the actual values.
                    (setf (request-values request) values phase :display
                          (request-printed-values request)
                          (if (eq :macroexpand-1 (request-operation request))
                              (print-expansion (first values))
                              (print-values values request)))))
             (ecase (request-operation request)
               (:query (setf (request-values request) (list (funcall (request-query request)))))
               (:eval
                ;; Editor breakpoints belong to this session. Keep ordinary
                ;; evaluations and the rest of the image free of these stops.
                (progv (when (request-debugger request)
                         (list (miricl-compiler::compiler-primitive 10 1 "%DEBUG-DEFAULT-LEVEL")
                               'miricl-debugger::%breakpoints))
                       (when (request-debugger request)
                         (list 3 (append (session-breakpoints (request-session request))
                                         miricl-debugger::%breakpoints)))
                  (funcall *call-with-references* (lambda () (evaluate-source request #'finish)))))
               (:compile-and-load (finish (funcall *call-with-references* (lambda () (compile-source request)))))
               (:macroexpand-1
                (with-request-input (stream request)
                  (setf phase :read)
                  (multiple-value-bind (form origin) (read-query-form stream)
                    ;; A successful trailing EOF check has advanced the
                    ;; reader. Restore only the first actual occurrence.
                    (let ((miricl-debugger::*origin* origin))
                      (setf phase :validate)
                      (check-query-form-spine form)
                      (setf phase :expand)
                      (finish (multiple-value-list (macroexpand-1 form nil))))))))))
         (lambda () phase) request)
      (if (null condition)
          (values :ok nil)
          (handler-case
              (let* ((copy (publish-failure request condition provisional))
                     (text (if copy (miricl-debugger:format-diagnostic copy)
                               "The Lisp request failed.")))
                (values :error
                        (if (eq :macroexpand-1 (request-operation request))
                            (query-failure-description text phase
                              (and copy (not (getf copy :hide-excerpts)) (request-source request)))
                            text)))
            (request-cancelled (c) (error c))
            (serious-condition ()
              (values :error "The Lisp request failed while formatting a condition.")))))))

(defun execute-request (session request)
  ;; Scalar reader/printer controls reset for each request; the explicitly
  ;; owned readtable and package remain session state.
  (with-standard-io-syntax
   (let* ((sink (make-instance 'capture-stream))
         (*package* (request-package request)) (*readtable* (session-readtable session))
         (miricl-compiler:*compile-evaluations* (session-compile-evaluations session))
         (miricl-debugger:*compiler-notes* (request-compiler-notes request))
         (miricl-debugger::*diagnostic-cancellation* 'request-cancelled)
         (miricl-debugger:*diagnostic-observer*
           (lambda (record condition) (publish-diagnostic request record condition t)))
         (*standard-output* sink) (*error-output* sink) (*trace-output* sink)
         (*print-readably* nil)
         (*standard-input* (make-instance 'unavailable-input))
         (*terminal-io* (make-two-way-stream *standard-input* sink))
         (*query-io* *terminal-io*) (*debug-io* *terminal-io*)
         (* (first (session-history session))) (** (second (session-history session)))
         (*** (third (session-history session))) (+ (fourth (session-history session)))
         (++ (fifth (session-history session))) (+++ (sixth (session-history session)))
         (/ (seventh (session-history session))) (// (eighth (session-history session)))
         (/// (ninth (session-history session))) (state :ok) (failure nil))
    (unwind-protect
         (handler-case
             (multiple-value-setq (state failure) (run-operation request))
           (request-cancelled ()
             (setf state :cancelled failure "The Lisp request was cancelled.")))
      (miricl-threads:without-interrupts
        (setf (request-output request) (captured-string sink)
              (request-package request) (if (request-query request) (session-package session) *package*)
              (session-package session) (request-package request))
        (unless (request-query request)
          (setf (session-readtable session) *readtable*
              (session-compile-evaluations session) miricl-compiler:*compile-evaluations*
              (session-history session) (list * ** *** + ++ +++ / // ///)))))
    (values state failure))))

(defun notify-request (session request callback)
  (when callback
    (handler-case (funcall callback request)
      (serious-condition (condition)
        (setf (session-notification-error session) (describe-safely condition))))))
(defun settle-request (session request state &optional condition)
  ;; Return the notification separately: callbacks never run with interrupts
  ;; deferred or with authority to cancel the next request.
  (miricl-threads:without-interrupts
    (let ((callback (request-callback request)))
      (when (request-compilation request)
        (setf (getf (request-compilation request) :diagnostics)
              (loop for report in (request-diagnostics request)
                    when (eq (getf report :severity) :warning) collect (getf report :message))))
      (setf (request-state request) state (request-condition request) condition
            (request-callback request) nil (request-source request) nil
            (request-debugger request) nil (request-query request) nil
            (request-observer request) nil (request-context request) nil
            (session-current session) nil)
      (retain-result session request)
      callback)))
(defun run-queue (session &optional predecessor)
  (let ((normal-exit nil))
    (unwind-protect
         (progn
           ;; Joining the new worker must also wait for the old one's cleanup.
           (when predecessor (miricl-threads:join-thread predecessor))
           (loop
             (let ((request nil) (callback nil))
               (miricl-threads:without-interrupts
                 (setf request (pop (session-queue session)) (session-current session) request)
                 (unless request
                   ;; Relinquish the queue atomically with observing it empty.
                   ;; The thread can still be alive when the next request arrives.
                   (setf normal-exit t (session-worker-retiring-p session) t)
                   (return))
                 (setf (request-state request) :running)
                 (let ((state :ok) (failure nil))
                   ;; An infrastructure failure during cleanup must still
                   ;; settle this job. Avoid a second arbitrary printer.
                   (handler-case
                       (when (escaping-condition
                              (lambda ()
                                (multiple-value-setq (state failure)
                                  (miricl-threads:with-interrupts (execute-request session request)))))
                         (setf state :error failure "The Lisp request could not be finalized."))
                     (request-cancelled ()
                       (setf state :cancelled failure "The Lisp request was cancelled.")))
                   (when (request-cancel-p request)
                     (setf state :cancelled failure "The Lisp request was cancelled."))
                   (setf callback (settle-request session request state failure))))
               (notify-request session request callback))))
      ;; Preserve the worker handle until it really dies. Unexpected nonlocal
      ;; exit still settles every accepted request and closes this session.
      (unless normal-exit
        (setf (session-live-p session) nil)
        (let ((pending (append (when (session-current session) (list (session-current session)))
                               (session-queue session))))
          (setf (session-queue session) nil)
          (dolist (request pending)
            (notify-request session request
              (settle-request session request :cancelled "The Lisp service worker exited."))))))))
(defun checked-context (operation source source-name revision start line column)
  (check-type source-name string)
  (unless (<= 1 (length source-name) 512) (error "Expected a source name of 1 to 512 characters."))
  (check-type revision (or null string (and fixnum (integer 0 *))))
  (when (and (stringp revision) (> (length revision) 128))
    (error "The source revision exceeds 128 characters."))
  (check-type start (and fixnum (integer 0 *)))
  (check-type line (and fixnum (integer 1 *)))
  (check-type column (and fixnum (integer 1 *)))
  (when (> (+ (max start line column) (length source)) most-positive-fixnum)
    (error "The submitted region exceeds the supported source position range."))
  (list :operation (if (eq operation :compile-and-load) :compile-file operation)
        :source (copy-seq source-name)
        :revision (if (stringp revision) (copy-seq revision) revision)
        :start start :line line :column column))
(defun submit (session operation source &key package callback history-p observer query debugger
                                            (compiler-notes miricl-debugger:*compiler-notes*)
                                            (source-name "<request>") revision
                                            (start 0) (line 1) (column 1))
  "Queue a source region at a zero-based character offset and one-based line
and column. OBSERVER receives each detached report and live condition on the
worker, or NIL for an opt-in compiler note. CALLBACK receives the settled
request, including REQUEST-DIAGNOSTICS. A :QUERY calls QUERY on the worker
and returns its primary value without printing. An :EVAL with DEBUGGER uses
DEBUG 3 by default and calls DEBUGGER with request and stop on the worker.
The editor responds with DEBUG-COMMAND or cancels the request."
  (check-type session session)
  (if (eq operation :query)
      (check-type query function)
      (when query (error "A query callback requires a query request.")))
  (when debugger
    (unless (eq operation :eval) (error "A live debugger requires an evaluation request."))
    (check-type debugger function))
  (unless (member operation '(:eval :compile-and-load :macroexpand-1 :query)) (error "Unknown Lisp service operation ~S." operation))
  (check-type source string)
  (unless (<= (length source) +source-limit+) (error "Lisp source exceeds the 1,048,576 character request limit."))
  (when callback (check-type callback function))
  (when observer (check-type observer function))
  (let ((package (checked-package (or package (session-package session))))
        (context (checked-context operation source source-name revision start line column)))
    (miricl-threads:without-interrupts
      (unless (session-live-p session) (error "The local Lisp session is closed."))
      (when (>= (+ (length (session-queue session)) (if (session-current session) 1 0)) +queue-limit+)
        (error "The local Lisp request queue is full."))
      (let ((request (%make-request :session session :id (incf (session-next-id session))
                       :operation operation :source (copy-seq source) :package package
                       :context context :observer observer :query query :debugger debugger :callback callback :history-p history-p
                       :compiler-notes (not (null compiler-notes)))))
        (setf (session-queue session) (nconc (session-queue session) (list request)))
        (unless (and (session-worker-alive-p session) (not (session-worker-retiring-p session)))
          (handler-case
              (let ((predecessor (session-worker session)))
                (setf (session-worker session)
                      (miricl-threads:make-thread (lambda () (run-queue session predecessor))
                                                  :name "Local Lisp service")
                      (session-worker-retiring-p session) nil))
            (serious-condition (condition)
              ;; A rejected submission cannot execute on some later submit.
              (setf (session-queue session) (delete request (session-queue session))
                    (request-callback request) nil (request-source request) nil
                    (request-debugger request) nil (request-query request) nil
                    (request-observer request) nil (request-context request) nil
                    (request-state request) :rejected)
              (error condition))))
        request))))
(defun cancel (session request)
  "Request cancellation of a queued or running request belonging to SESSION."
  (check-type session session) (check-type request request)
  (unless (eq session (request-session request)) (error "The request belongs to another Lisp session."))
  (miricl-threads:without-interrupts
    (when (member (request-state request) '(:queued :running))
      (setf (request-cancel-p request) t)
      (when (and (eq request (session-current session)) (session-worker-alive-p session))
        (miricl-threads:interrupt-thread
         (session-worker session)
         (lambda ()
           ;; A delayed interrupt must never abort the next queued request.
           (when (and (eq request (session-current session))
                      (eq :running (request-state request)))
             (error 'request-cancelled)))))))
  (values))
(defun close-session (session)
  "Stop accepting submissions, clear breakpoints and request cancellation of all pending work."
  (check-type session session)
  (setf (session-live-p session) nil (session-breakpoints session) nil)
  (when (session-current session) (cancel session (session-current session)))
  (dolist (request (session-queue session)) (cancel session request))
  (values))
