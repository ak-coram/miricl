;;;; Trace calls through live Vars. Inline and direct calls bypass Var roots.
(in-package #:miriclj.nrepl)

(defvar *trace-subscriptions* nil)
(defvar *trace-sequence* 0)
(defvar *call-depth* 0)
(defvar *traced-vars* (make-hash-table :test 'eq))
(defvar *traced-namespaces* nil)

(defun trace-id ()
  (princ-to-string (miricl-threads:without-interrupts (incf *trace-sequence*))))

(defun drop-trace-subscriptions (peer session)
  (miricl-threads:without-interrupts
    (dolist (entry *trace-subscriptions*)
      (let ((request (cdr entry)))
        (when (or (eq peer (request-peer request)) (eq session (request-session request)))
          (setf *trace-subscriptions* (remove entry *trace-subscriptions*))
          (ignore-errors (done request)))))))

(defun subscribe-trace (request)
  (let ((id (trace-id)) (peer (request-peer request)))
    (miricl-threads:without-interrupts
      (when (>= (count peer *trace-subscriptions*
                       :key (lambda (entry) (request-peer (cdr entry)))) 8)
        (error "Trace subscription limit reached."))
      (when (or (peer-closed peer) (session-closed (request-session request)))
        (error "Trace subscription on a closed session."))
      (setf (request-fields request) (if (field request "id") (dict "id" (field request "id")) (dict)))
      (respond request "cider/trace-subscribe" id)
      (push (cons id request) *trace-subscriptions*))))

(defun unsubscribe-trace (request)
  (miricl-threads:without-interrupts
    (let ((entry (assoc (field request "subscription") *trace-subscriptions* :test #'equal)))
      (when (and entry (eq (request-peer (cdr entry)) (request-peer request)))
        (setf *trace-subscriptions* (remove entry *trace-subscriptions*))
        (done (cdr entry))))
    (done request)))

(defun trace-preview (value)
  (with-output-to-string (stream)
    (miriclj::write-clj-value value stream t (cons 32 nil))))

(defun emit-trace (id name phase args value)
  (let ((event (dict "id" id "name" name "phase" phase "depth" *call-depth*)))
    (if (equal phase "call")
        (setf (gethash "args" event) (mapcar #'trace-preview args))
        (setf (gethash "value" event) value))
    (unless *trace-subscriptions*
      (if (equal phase "call")
          (format t "TRACE ~A: (~A~{ ~A~})~%" id name (gethash "args" event))
          (format t "TRACE ~A: => ~A~%" id value)))
    (dolist (entry *trace-subscriptions*)
      ;; Never enqueue an event after the subscription's terminal response.
      (ignore-errors
        (let* ((request (cdr entry))
               (bytes (response-bytes request (dict "cider/trace-event" event))))
          (miricl-threads:without-interrupts
            (when (member entry *trace-subscriptions*)
              (send-frame (request-peer request) bytes))))))))

(defun invoke-traced (name function args)
  (let ((id (trace-id)) (returned nil) (result nil))
    (ignore-errors (emit-trace id name "call" args nil))
    (unwind-protect
         (progn
           (setf result (let ((*call-depth* (1+ *call-depth*)))
                          (apply #'miriclj::invoke-value function args))
                 returned t)
           result)
      (ignore-errors
        (emit-trace id name "return" nil (if returned (trace-preview result) "#<aborted>"))))))

(defun forget-var-trace (var)
  (remhash var *traced-vars*))

(defun active-var-trace (var)
  ;; A definition or watch may have replaced the wrapper. Never restore
  ;; an older root over a subsequent definition.
  (miricl-threads:without-interrupts
    (let ((pair (gethash var *traced-vars*)))
      (when pair
        (if (and (eq (car pair) (miriclj::clj-var-root var))
                 (eq var (miriclj::find-var (miriclj::clj-var-qualified-name var)))) pair
            (progn (forget-var-trace var) nil))))))

(defun swap-trace-root (var old new tracing)
  ;; Like PUBLISH-VAR-ROOT under the recursive Var lock, but the
  ;; replacement is only valid for the root captured before validation.
  (let* ((state (miriclj::clj-var-state var))
         (validator (miriclj::reference-state-validator state)))
    (miriclj::validate-reference validator new)
    (miricl-threads:without-interrupts
      (unless (and (eq var (miriclj::find-var (miriclj::clj-var-qualified-name var)))
                   (eq validator (miriclj::reference-state-validator state))
                   (eq old (miriclj::clj-var-root var)))
        (error "Var changed while toggling trace: ~A" (miriclj::clj-var-qualified-name var)))
      (setf (miriclj::clj-var-root var) new)
      (if tracing (setf (gethash var *traced-vars*) (cons new old)) (forget-var-trace var)))
    (unwind-protect
         (miriclj::notify-watches (miriclj::reference-state-watches state) var old new)
      (active-var-trace var))))

(defun set-var-trace (var mode)
  (miricl-threads:with-recursive-lock-held
      ((miriclj::reference-state-lock (miriclj::clj-var-state var)))
    (let* ((name (miriclj::clj-var-qualified-name var))
           (active (active-var-trace var)) (root (miriclj::clj-var-root var)))
      (cond
        ((or (eq mode :off) (and active (eq mode :toggle)))
         (when active (swap-trace-root var root (cdr active) nil))
         "untraced")
        (active "traced")
        ((or (miriclj::clj-var-macro-p var)
             (not (or (functionp root) (miriclj::clj-function-p root))))
         "not-traceable")
        (t
         (let ((wrapper nil))
           (setf wrapper
                 (lambda (&rest args)
                   (if (eq wrapper (car (active-var-trace var)))
                       (invoke-traced name root args)
                       (apply #'miriclj::invoke-value root args))))
           (swap-trace-root var root wrapper t)
           (if (active-var-trace var) "traced" "untraced")))))))

(defun traced-vars ()
  (miricl-threads:without-interrupts
    (loop for var being the hash-keys of *traced-vars* when (active-var-trace var) collect var)))

(defun traced-namespaces ()
  ;; Removing and recreating a namespace can happen between two requests.
  ;; Only the original namespace owns its trace.
  (miricl-threads:without-interrupts
    (loop for owner in *traced-namespaces*
          for name = (miriclj::named-value-text (miriclj::clj-namespace-name owner))
          if (eq owner (gethash name miriclj::*namespaces*)) collect name
          else do (setf *traced-namespaces* (remove owner *traced-namespaces*)))))

(defun trace-operation (job)
  (let* ((op (field job "op")) (ns (field job "ns")) (sym (field job "sym"))
         (owner (gethash ns miriclj::*namespaces*)))
    (cond
      ((equal op "cider/list-traced")
       (dict "traced-vars" (mapcar #'miriclj::clj-var-qualified-name (traced-vars))
             "traced-nses" (traced-namespaces)))
      ((equal op "cider/untrace-all")
       (let ((vars (traced-vars)))
         (dolist (var vars) (set-var-trace var :off))
         (setf *traced-namespaces* nil)
         (dict "untraced-count" (length vars))))
      ((equal op "cider/toggle-trace-var")
       (unless (and (stringp ns) (stringp sym)) (error "Expected namespace and symbol strings."))
       (let ((var (and owner
                       (miriclj::resolved-var ns nil (miriclj::%name :symbol sym)))))
         (dict "var-name" (if var (miriclj::clj-var-qualified-name var) sym)
               "var-status" (if var (set-var-trace var :toggle) "not-found"))))
      ((not owner) (dict "ns-status" "not-found"))
      (t
       (let ((off (member owner *traced-namespaces*)))
         (dolist (var (registry-vars ns)) (set-var-trace var (if off :off :on)))
         (miricl-threads:without-interrupts
           (if off (setf *traced-namespaces* (remove owner *traced-namespaces*))
               (pushnew owner *traced-namespaces*)))
         (dict "ns-status" (if off "untraced" "traced")))))))

(defun queue-trace (request)
  (queue-job request (lambda (job) (with-session job (lambda () (trace-operation job))))))

(register "cider/trace-subscribe" 'subscribe-trace "Stream calls and returns until unsubscribed."
          (dict) (dict) (dict "cider/trace-subscribe" "Subscription ID." "cider/trace-event" "Call or return."))
(register "cider/trace-unsubscribe" 'unsubscribe-trace "Close a trace stream."
          (dict "subscription" "Subscription ID.") (dict) (dict))
(register "cider/toggle-trace-var" 'queue-trace "Toggle tracing a function Var."
          (dict "ns" "Namespace." "sym" "Symbol.") (dict) (dict "var-status" "Trace status."))
(register "cider/toggle-trace-ns" 'queue-trace "Toggle tracing functions in a namespace."
          (dict "ns" "Namespace.") (dict) (dict "ns-status" "Trace status."))
(register "cider/list-traced" 'queue-trace "List traced names."
          (dict) (dict) (dict "traced-vars" "Vars." "traced-nses" "Namespaces."))
(register "cider/untrace-all" 'queue-trace "Remove all traces."
          (dict) (dict) (dict "untraced-count" "Number of untraced functions."))
