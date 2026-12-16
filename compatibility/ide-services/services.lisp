;;;; Optional same-heap services shared by editor and IDE protocol adapters.
(defpackage #:miricl-ide-services
  (:use #:cl)
  (:export #:make-session #:session-package #:session-readtable #:session-live-p
           #:session-worker-alive-p #:close-session #:submit #:cancel #:result
           #:forget-result #:request-id #:request-state #:request-values
           #:request-output #:request-printed-values #:request-condition #:request-diagnostics
           #:request-package #:request-start-package #:request-compilation #:request-operation
           #:request-cancelled #:input-unavailable #:debugger-unavailable))
(in-package #:miricl-ide-services)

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
  package readtable (live-p t) worker current (queue nil) (next-id 0)
  (results nil) (history (make-list 9)) compile-evaluations notification-error)
(defstruct (request (:constructor %make-request))
  session id operation source context package start-package callback observer history-p
  (state :queued) (values nil) (output "") (printed-values "") condition
  compilation diagnostics compiler-notes (cancel-p nil))
(defun make-session (&key (package "CL-USER") (readtable *readtable*))
  (check-type readtable readtable)
  (%make-session :package (checked-package package) :readtable (copy-readtable readtable)
                 :compile-evaluations miricl-compiler:*compile-evaluations*))
(defun session-worker-alive-p (session)
  (check-type session session)
  (let ((worker (session-worker session)))
    (cond ((null worker) nil)
          ((miricl-threads:thread-alive-p worker) t)
          (t (setf (session-worker session) nil) nil))))
(defun result (session id)
  (check-type session session) (check-type id (integer 1 *))
  (cdr (assoc id (session-results session))))
(defun forget-result (session id)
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

(defun escaping-condition (function &optional phase)
  ;; A HANDLER-CASE for SERIOUS-CONDITION would also intercept a returning
  ;; (SIGNAL 'ERROR). Decline every notification and leave only on debugger
  ;; entry. Preserve the active site there, but defer the report until the
  ;; transfer has survived user cleanup forms. A successful call returns NIL.
  (let ((tag (list nil)) (notified nil))
    (catch tag
      (let ((*debugger-hook*
              (lambda (condition hook)
                (declare (ignore hook))
                (unless (or (null phase) (eq condition notified))
                  ;; INVOKE-DEBUGGER without a preceding notification.
                  (setf condition (make-condition 'debugger-unavailable
                                    :description (describe-safely condition))))
                (throw tag
                  (values condition
                          (when phase
                            (handler-case
                                (miricl-debugger:condition-diagnostic condition
                                 :phase (funcall phase) :provisional t)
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
               (:eval (evaluate-source request #'finish))
               (:compile-and-load (finish (compile-source request)))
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
         (lambda () phase))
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
              (request-package request) *package*
              (session-package session) *package*
              (session-readtable session) *readtable*
              (session-compile-evaluations session) miricl-compiler:*compile-evaluations*
              (session-history session) (list * ** *** + ++ +++ / // ///))))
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
            (request-observer request) nil (request-context request) nil
            (session-current session) nil)
      (retain-result session request)
      callback)))
(defun run-queue (session)
  (let ((normal-exit nil))
    (unwind-protect
         (progn
           (loop
             (let ((request nil) (callback nil))
               (miricl-threads:without-interrupts
                 (setf request (pop (session-queue session)) (session-current session) request)
                 (unless request (return))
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
               (notify-request session request callback)))
           (setf normal-exit t))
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
(defun submit (session operation source &key package callback history-p observer
                                            (compiler-notes miricl-debugger:*compiler-notes*)
                                            (source-name "<request>") revision
                                            (start 0) (line 1) (column 1))
  "Queue a source region at a zero-based character offset and one-based line
and column. OBSERVER receives each detached report and live condition on the
worker, or NIL for an opt-in compiler note. CALLBACK receives the settled
request, including REQUEST-DIAGNOSTICS."
  (check-type session session)
  (unless (member operation '(:eval :compile-and-load :macroexpand-1)) (error "Unknown Lisp service operation ~S." operation))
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
                       :context context :observer observer :callback callback :history-p history-p
                       :compiler-notes (not (null compiler-notes)))))
        (setf (session-queue session) (nconc (session-queue session) (list request)))
        (unless (session-worker-alive-p session)
          (handler-case
              (setf (session-worker session)
                    (miricl-threads:make-thread (lambda () (run-queue session)) :name "Local Lisp service"))
            (serious-condition (condition)
              ;; A rejected submission cannot execute on some later submit.
              (setf (session-queue session) (delete request (session-queue session))
                    (request-callback request) nil (request-source request) nil
                    (request-observer request) nil (request-context request) nil
                    (request-state request) :rejected)
              (error condition))))
        request))))
(defun cancel (session request)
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
  (check-type session session)
  (setf (session-live-p session) nil)
  (when (session-current session) (cancel session (session-current session)))
  (dolist (request (session-queue session)) (cancel session request))
  (values))
