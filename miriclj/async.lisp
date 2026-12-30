;;;; Blocking references, asynchronous dispatch and transactional refs.
(in-package :miriclj)

(defun start-async-thread (function name)
  #+sbcl (sb-thread:make-thread function :name name)
  #-sbcl (miricl-threads:make-thread function :name name))

(defun new-waiter ()
  #+sbcl (sb-thread:make-semaphore :count 0)
  #-sbcl (miricl-threads:make-semaphore :count 0))

(defun wait-for-signal (waiter timeout)
  #+sbcl (sb-thread:wait-on-semaphore waiter :timeout timeout)
  #-sbcl (miricl-threads:wait-on-semaphore waiter :timeout timeout))

(defun wake-waiter (waiter)
  #+sbcl (sb-thread:signal-semaphore waiter)
  #-sbcl (miricl-threads:signal-semaphore waiter))

(defvar *monitor-registry-state* (make-reference-state))
(defvar *active-monitors* nil)

(defun invoke-with-monitor (object thunk)
  (unless object (raise-clj :type "Cannot lock nil"))
  ;; Each holder or waiter keeps the monitor live until it leaves. Register
  ;; before waiting so overlapping calls always select the same recursive lock.
  (let ((entry (cons object nil)))
    (unwind-protect
         (progn
           (with-reference-lock (*monitor-registry-state*)
             (setf (cdr entry) (or (cdr (assoc object *active-monitors* :test #'identical-value-p))
                                   (make-reference-state)))
             (push entry *active-monitors*))
           (with-reference-lock ((cdr entry)) (invoke-value-0 thunk)))
      (with-reference-lock (*monitor-registry-state*)
        (setf *active-monitors* (delete entry *active-monitors* :test #'eq))))))

(install-var "miriclj.internal" "invoke-with-monitor" #'invoke-with-monitor)

;; Keep the native lock itself as the Clojure value. Explicit acquisitions
;; and scoped acquisitions share ownership and recursion depth.
#-sbcl
(defun check-thread-lock (lock recursive)
  (unless (if recursive (miricl-threads:recursive-lock-p lock) (miricl-threads:lockp lock))
    (raise-clj :type "Expected a ~Alock" (if recursive "recursive " "nonrecursive "))))

#-sbcl
(progn
  (install-var "miriclj.internal" "make-lock"
    (lambda (recursive name)
      (when (and name (not (stringp name))) (raise-clj :type "Expected a lock name string"))
      (if (truthy-p recursive)
          (miricl-threads:make-recursive-lock :name name)
          (miricl-threads:make-lock :name name))))
  (install-var "miriclj.internal" "acquire-lock"
    (lambda (recursive lock wait timeout)
      (check-thread-lock lock (truthy-p recursive))
      (unless (or (null timeout) (and (realp timeout) (not (minusp timeout))))
        (raise-clj :argument "Expected a nonnegative lock timeout in seconds"))
      (handler-case
          (clj-bool (if (truthy-p recursive)
                        (miricl-threads:acquire-recursive-lock lock :wait (truthy-p wait) :timeout timeout)
                        (miricl-threads:acquire-lock lock :wait (truthy-p wait) :timeout timeout)))
        (miricl-threads:thread-error (e) (raise-clj :argument "~A" e)))))
  (install-var "miriclj.internal" "release-lock"
    (lambda (recursive lock)
      (check-thread-lock lock (truthy-p recursive))
      (handler-case
          (if (truthy-p recursive)
              (miricl-threads:release-recursive-lock lock)
              (miricl-threads:release-lock lock))
        (miricl-threads:thread-error (e) (raise-clj :argument "~A" e)))))
  (install-var "miriclj.threads" "current-thread" #'miricl-threads:current-thread)
  (install-var "miriclj.internal" "call-without-interrupts"
    (lambda (f) (miricl-threads:without-interrupts (invoke-value-0 f)))))

(defstruct (clj-delay (:constructor new-delay (thunk)))
  thunk value failure trace (state (make-reference-state)))

(defun force-delay (delay)
  (with-reference-lock ((clj-delay-state delay))
    (when (clj-delay-thunk delay)
      (cache-failure
        (lambda () (setf (clj-delay-value delay) (invoke-value-0 (clj-delay-thunk delay))))
        (lambda (condition trace)
          (setf (clj-delay-failure delay) condition (clj-delay-trace delay) trace)))
      (setf (clj-delay-thunk delay) nil))
    (if (clj-delay-failure delay)
        (with-caught-throw (clj-delay-failure delay) (clj-delay-trace delay)
          (lambda () (error (clj-delay-failure delay))))
        (clj-delay-value delay))))

(defcore "delay?" (1 1) (value) (clj-bool (clj-delay-p value)))
(defcore "force" (1 1) (value) (if (clj-delay-p value) (force-delay value) value))

(defstruct completion status value waiters (state (make-reference-state)))
(defstruct (clj-promise (:include completion)))
(defstruct (clj-future (:include completion)) thread trace)

(defun complete-pending (object status value &optional trace)
  (with-reference-lock ((completion-state object))
    (unless (completion-status object)
      (when (eq status :error) (setf (clj-future-trace object) trace))
      (setf (completion-value object) value (completion-status object) status)
      (dolist (waiter (completion-waiters object)) (wake-waiter waiter))
      (setf (completion-waiters object) nil)
      object)))

(defun completion-result (object)
  (case (completion-status object)
    (:value (completion-value object))
    (:error
     (with-caught-throw (completion-value object) (clj-future-trace object)
       (lambda ()
         (error 'clj-error :category :execution :cause (completion-value object)
                :message (format nil "Future failed: ~A" (completion-value object))))))
    (:cancelled (raise-clj :cancellation "Future was cancelled"))))

(defun read-completion (object ms default)
  ;; A separate semaphore per reader supports broadcast, timeout and a signal
  ;; racing the interval between registration and parking.
  (let ((waiter nil))
    (unwind-protect
         (progn
           (with-reference-lock ((completion-state object))
             (when (completion-status object) (return-from read-completion (completion-result object)))
             (when (and ms (<= ms 0)) (return-from read-completion default))
             (setf waiter (new-waiter))
             (push waiter (completion-waiters object)))
           ;; A synchronous JS callback can reenter the recursive lock and
           ;; deliver between the first status check and waiter registration.
           (if (or (completion-status object) (wait-for-signal waiter (and ms (/ ms 1000))))
               (completion-result object)
               default))
      (when waiter
        (with-reference-lock ((completion-state object))
          (setf (completion-waiters object) (delete waiter (completion-waiters object))))))))

(defcore-forward "promise" (0 0) make-clj-promise)
(defcore-forward "deliver" (2 2) invoke-value-1)

(defvar *executing-future* nil)

(defcore "future-call" (1 1) (function)
  (let ((future (make-clj-future)) (bindings *var-bindings*)
        (namespace *current-namespace*) (mode *evaluation-mode*))
    (with-reference-lock ((completion-state future))
      (setf (clj-future-thread future)
            (start-async-thread
             (lambda ()
               (let ((*var-bindings* bindings) (*conveyed-bindings* bindings) (*pushed-bindings* nil)
                     (*current-namespace* namespace) (*evaluation-mode* mode))
                 (unwind-protect
                      (cache-failure
                        (lambda ()
                          (let ((*executing-future* future))
                            (unless (completion-status future)
                              (complete-pending future :value (invoke-value-0 function)))))
                        (lambda (condition trace) (complete-pending future :error condition trace)))
                   (with-reference-lock ((completion-state future))
                     (setf (clj-future-thread future) nil)))))
             "Clojure future")))
    future))

(defun require-future (future)
  (unless (clj-future-p future) (raise-clj :type "Expected a future"))
  future)

(defcore "future?" (1 1) (v) (clj-bool (clj-future-p v)))
(defcore "future-done?" (1 1) (v) (clj-bool (completion-status (require-future v))))
(defcore "future-cancelled?" (1 1) (v)
  (clj-bool (eq :cancelled (completion-status (require-future v)))))
(defcore "future-cancel" (1 1) (v)
  (require-future v)
  (let ((thread nil) (cancelled nil))
    (with-reference-lock ((completion-state v))
      (setf cancelled (complete-pending v :cancelled nil))
      (when cancelled (setf thread (clj-future-thread v))))
    (when thread
      (flet ((interrupt ()
               ;; Cancellation may arrive before the worker starts or after
               ;; its handler has exited. Only interrupt inside that handler.
               (when (eq v *executing-future*) (raise-clj :interrupted "Future interrupted"))))
        ;; A worker can exit after the cancellation has already been published.
        #+sbcl (handler-case (sb-thread:interrupt-thread thread #'interrupt)
                 (sb-thread:interrupt-thread-error () nil))
        #-sbcl (handler-case (miricl-threads:interrupt-thread thread #'interrupt)
                 (miricl-threads:thread-error () nil))))
    (clj-bool cancelled)))

(defstruct clj-agent value state queue tail busy failure mode handler)
(defvar *agent-sends* nil)
(defstruct transaction point entries sends)
(defvar *transaction* nil)

(defun require-agent (agent)
  (unless (clj-agent-p agent) (raise-clj :type "Expected an agent"))
  agent)

(defun agent-mode (mode)
  (unless (member mode (list (keyword-value "fail") (keyword-value "continue")))
    (raise-clj :argument "Agent error mode must be :fail or :continue"))
  mode)

(defcore "agent" (1 nil) (value &rest options)
  (let* ((opts (reference-options options))
         (handler (value-get opts (keyword-value "error-handler")))
         (mode (value-get opts (keyword-value "error-mode"))))
    (unless (truthy-p handler) (setf handler nil))
    (check-reference-callback handler)
    (make-clj-agent :value value :state (initial-reference-state value opts)
                    :handler handler :mode (if (truthy-p mode) (agent-mode mode)
                                             (keyword-value (if handler "continue" "fail"))))))

(defcore "agent-error" (1 1) (agent) (clj-agent-failure (require-agent agent)))
(defcore "error-handler" (1 1) (agent) (clj-agent-handler (require-agent agent)))
(defcore "error-mode" (1 1) (agent) (clj-agent-mode (require-agent agent)))
(defcore "set-error-handler!" (2 2) (agent function)
  (check-reference-callback function)
  (setf (clj-agent-handler (require-agent agent)) function)
  nil)
(defcore "set-error-mode!" (2 2) (agent mode)
  (setf (clj-agent-mode (require-agent agent)) (agent-mode mode))
  nil)

(defun release-agent-sends ()
  (let ((sends (and *agent-sends* (nreverse (car *agent-sends*)))))
    (when *agent-sends* (setf (car *agent-sends*) nil))
    (dolist (send sends) (funcall send))
    (length sends)))

(defcore-forward "release-pending-sends" (0 0) release-agent-sends)

(defun run-agent-action (agent action)
  (destructuring-bind (function args bindings namespace mode) action
    (let ((*var-bindings* bindings) (*conveyed-bindings* bindings) (*pushed-bindings* nil)
          (*current-namespace* namespace) (*evaluation-mode* mode) (*agent-sends* (list nil)))
      (handler-case
          (let* ((old (clj-agent-value agent))
                 (new (apply-values function old (%collection :list args)))
                 (watches (with-reference-lock ((clj-agent-state agent))
                            (validate-reference (reference-state-validator (clj-agent-state agent)) new)
                            (setf (clj-agent-value agent) new)
                            (reference-state-watches (clj-agent-state agent)))))
            (notify-watches watches agent old new)
            (release-agent-sends)
            nil)
        (error (condition)
          (setf *agent-sends* nil)
          (when (clj-agent-handler agent)
            (handler-case (invoke-value-2 (clj-agent-handler agent) agent condition) (error () nil)))
          (when (eq (clj-agent-mode agent) (keyword-value "fail")) condition))))))

(defun run-agent-queue (agent)
  (loop
    (let ((action
            (with-reference-lock ((clj-agent-state agent))
              (when (or (clj-agent-failure agent) (null (clj-agent-queue agent)))
                (setf (clj-agent-busy agent) nil)
                (return-from run-agent-queue nil))
              (prog1 (pop (clj-agent-queue agent))
                (unless (clj-agent-queue agent) (setf (clj-agent-tail agent) nil))))))
      (let ((failure (run-agent-action agent action)))
        (when failure
          (with-reference-lock ((clj-agent-state agent))
            (setf (clj-agent-failure agent) failure (clj-agent-busy agent) nil))
          (return))))))

(defun start-agent-queue (agent)
  ;; The caller holds the queue lock.
  (unless (or (clj-agent-busy agent) (clj-agent-failure agent) (null (clj-agent-queue agent)))
    (start-async-thread (lambda () (run-agent-queue agent)) "Clojure agent")
    (setf (clj-agent-busy agent) t)))

(defun enqueue-agent-action (agent action)
  (with-reference-lock ((clj-agent-state agent))
    (let ((node (list action)))
      (if (clj-agent-tail agent) (setf (cdr (clj-agent-tail agent)) node)
          (setf (clj-agent-queue agent) node))
      (setf (clj-agent-tail agent) node))
    (start-agent-queue agent)))

(defun send-agent (agent function args)
  (require-agent agent)
  (when (clj-agent-failure agent)
    (error 'clj-error :category :state :message "Agent is failed and needs a restart"
                      :cause (clj-agent-failure agent)))
  (let* ((bindings (acons (mark-var-bound (var-at-key 'miriclj.user::|clojure.core/*agent*|)) agent *var-bindings*))
         (action (list function args bindings *current-namespace* *evaluation-mode*))
         (send (lambda () (enqueue-agent-action agent action))))
    (cond (*transaction* (push send (transaction-sends *transaction*)))
          (*agent-sends* (push send (car *agent-sends*)))
          (t (funcall send))))
  agent)

(defcore "send" (2 nil) (a f &rest args) (send-agent a f args))
(defcore "send-off" (2 nil) (a f &rest args) (send-agent a f args))

(defcore "restart-agent" (2 nil) (agent value &rest options)
  (require-agent agent)
  (let ((clear (truthy-p (value-get (reference-options options) (keyword-value "clear-actions")))))
    (with-reference-lock ((clj-agent-state agent))
      (unless (clj-agent-failure agent) (raise-clj :state "Agent does not need a restart"))
      (validate-reference (reference-state-validator (clj-agent-state agent)) value)
      (when clear (setf (clj-agent-queue agent) nil (clj-agent-tail agent) nil))
      (setf (clj-agent-value agent) value (clj-agent-failure agent) nil)
      (start-agent-queue agent)))
  value)

(defun await-agents (agents ms)
  (when (or *transaction* (truthy-p (read-var-key 'miriclj.user::|clojure.core/*agent*|)))
    (raise-clj :state "Cannot await in a transaction or an agent action"))
  ;; Queue a barrier action on each agent. Work dispatched later cannot extend
  ;; the wait, while clearing a failed agent's actions discards its barrier too.
  (let ((completion (make-clj-promise)) (remaining (length agents)))
    (when (zerop remaining) (return-from await-agents t))
    (dolist (agent agents)
      (send-agent agent (lambda (value)
                          (with-reference-lock ((completion-state completion))
                            (when (zerop (decf remaining)) (complete-pending completion :value t)))
                          value)
                  nil))
    (read-completion completion ms :false)))

(defcore "await" (0 nil) (&rest agents) (await-agents agents nil) nil)
(defcore "await1" (1 1) (agent)
  (require-agent agent)
  (when (with-reference-lock ((clj-agent-state agent))
          (or (clj-agent-busy agent) (clj-agent-queue agent)))
    (await-agents (list agent) nil))
  agent)
(defcore "await-for" (1 nil) (ms &rest agents)
  (await-agents agents (checked-fixed-integer ms -9223372036854775808 9223372036854775807 t)))

(defstruct clj-ref value state (version 0) history (minimum 0) (maximum 10) misses)
(defstruct transaction-entry ref value set-p ensured commutes)
(defvar *transaction-clock* 0)
(defvar *transaction-state* (make-reference-state))

(defun history-limit (value)
  (checked-fixed-integer value -2147483648 2147483647 t))

(defcore "ref" (1 nil) (value &rest options)
  (let* ((opts (reference-options options))
         (minimum (value-get opts (keyword-value "min-history") 0))
         (maximum (value-get opts (keyword-value "max-history") 10))
         (state (initial-reference-state value opts)))
    ;; Validator changes and commit run under the same lock as publication.
    (setf (reference-state-lock state) (reference-state-lock *transaction-state*))
    (make-clj-ref :value value :state state
                  :minimum (history-limit minimum) :maximum (history-limit maximum))))

(defun require-ref (ref)
  (unless (clj-ref-p ref) (raise-clj :type "Expected a transactional ref"))
  ref)

(defcore "ref-history-count" (1 1) (ref) (length (clj-ref-history (require-ref ref))))
(defcore "ref-min-history" (1 2) (ref &optional (n nil supplied))
  (require-ref ref)
  (if supplied (progn (setf (clj-ref-minimum ref) (history-limit n)) ref)
      (clj-ref-minimum ref)))
(defcore "ref-max-history" (1 2) (ref &optional (n nil supplied))
  (require-ref ref)
  (if supplied (progn (setf (clj-ref-maximum ref) (history-limit n)) ref)
      (clj-ref-maximum ref)))

(defun transaction-entry-for (ref &optional commuting)
  (require-ref ref)
  (unless *transaction* (raise-clj :state "No transaction is running"))
  (or (find ref (transaction-entries *transaction*) :key #'transaction-entry-ref)
      (with-reference-lock (*transaction-state*)
        (let* ((point (transaction-point *transaction*))
               (value
                 (if (or commuting (<= (clj-ref-version ref) point))
                     (clj-ref-value ref)
                     (let ((prior (find-if (lambda (pair) (<= (car pair) point))
                                           (clj-ref-history ref))))
                       (unless prior
                         (setf (clj-ref-misses ref) t)
                         (throw *transaction* nil))
                       (cdr prior))))
               (entry (make-transaction-entry :ref ref :value value)))
          (push entry (transaction-entries *transaction*))
          entry))))

(defun read-transactional-ref (ref)
  (if *transaction* (transaction-entry-value (transaction-entry-for ref))
      (with-reference-lock (*transaction-state*) (clj-ref-value ref))))

(defun stage-ref-value (entry value)
  (when (transaction-entry-commutes entry) (raise-clj :state "Cannot set a ref after commute"))
  (when (> (clj-ref-version (transaction-entry-ref entry)) (transaction-point *transaction*))
    (throw *transaction* nil))
  (setf (transaction-entry-set-p entry) t (transaction-entry-value entry) value))

(defcore "ref-set" (2 2) (ref value) (stage-ref-value (transaction-entry-for ref) value))
(defcore "alter" (2 nil) (ref function &rest args)
  (let ((entry (transaction-entry-for ref)))
    (stage-ref-value entry (apply-values function (transaction-entry-value entry) (%collection :list args)))))
(defcore "commute" (2 nil) (ref function &rest args)
  (let ((entry (transaction-entry-for ref t)) (tail (%collection :list args)))
    (push (cons function tail) (transaction-entry-commutes entry))
    (setf (transaction-entry-value entry) (apply-values function (transaction-entry-value entry) tail))))
(defcore "ensure" (1 1) (ref)
  (let ((entry (transaction-entry-for ref)))
    (when (> (clj-ref-version ref) (transaction-point *transaction*)) (throw *transaction* nil))
    (setf (transaction-entry-ensured entry) t)
    (transaction-entry-value entry)))

(defun record-ref-history (ref)
  (let* ((history (clj-ref-history ref)) (count (length history))
         (grow (or (< count (clj-ref-minimum ref))
                   (and (clj-ref-misses ref) (< count (clj-ref-maximum ref))))))
    (when (or grow history)
      (setf (clj-ref-history ref)
            (cons (cons (clj-ref-version ref) (clj-ref-value ref))
                  (if grow history (butlast history))))
      (when grow (setf (clj-ref-misses ref) nil)))))

(defun commit-transaction (tx)
  (with-reference-lock (*transaction-state*)
    (let ((updates nil) (watches nil))
      (dolist (entry (transaction-entries tx))
        (let ((ref (transaction-entry-ref entry)))
          (when (and (or (transaction-entry-set-p entry) (transaction-entry-ensured entry))
                     (> (clj-ref-version ref) (transaction-point tx)))
            (throw tx nil))
          (when (or (transaction-entry-set-p entry) (transaction-entry-commutes entry))
            (push entry updates))))
      (dolist (entry updates)
        (let ((ref (transaction-entry-ref entry)))
          (unless (transaction-entry-set-p entry)
            (setf (transaction-entry-value entry) (clj-ref-value ref))
            (dolist (call (reverse (transaction-entry-commutes entry)))
              (setf (transaction-entry-value entry)
                    (apply-values (car call) (transaction-entry-value entry) (cdr call)))))
          (validate-reference (reference-state-validator (clj-ref-state ref)) (transaction-entry-value entry))))
      ;; No user callbacks between the first and last publication.
      (when updates
        (incf *transaction-clock*)
        (dolist (entry updates)
          (let* ((ref (transaction-entry-ref entry)) (value (transaction-entry-value entry))
                 (callbacks (reference-state-watches (clj-ref-state ref))))
            (when callbacks (push (list callbacks ref (clj-ref-value ref) value) watches))
            (record-ref-history ref)
            (setf (clj-ref-value ref) value (clj-ref-version ref) *transaction-clock*))))
      watches)))

(defun run-transaction (thunk)
  (when *transaction* (return-from run-transaction (invoke-value-0 thunk)))
  (loop repeat 10000 do
    (let* ((tx (make-transaction :point (with-reference-lock (*transaction-state*) *transaction-clock*)))
           (result nil) (watches nil))
      (when (catch tx
              (let ((*transaction* tx))
                (setf result (invoke-value-0 thunk) watches (commit-transaction tx))
                t))
        (dolist (watch watches) (apply #'notify-watches watch))
        ;; Re-enter the surrounding agent action's send context, if any.
        (dolist (send (nreverse (transaction-sends tx)))
          (if *agent-sends* (push send (car *agent-sends*)) (funcall send)))
        (return-from run-transaction result))))
  (raise-clj :state "Transaction exceeded the retry limit"))

(install-var "miriclj.internal" "delay" #'new-delay)
(install-var "miriclj.internal" "transaction" #'run-transaction)
(install-var "miriclj.internal" "check-io"
  (lambda (message)
    (when *transaction* (raise-clj :state "~A" message))))

;; Translate only errors raised by the prompt protocol. The shared driver
;; disables this hook during user calls so their exceptions keep identity.
#+miricl
(defun prompt-rejection (reason)
  (if (eq reason :type)
      (raise-clj :type "Expected a prompt or continuation handle")
      (raise-clj :state "Inactive prompt, blocked suspension or unavailable continuation")))

#+miricl
(defun prompt-operation (name function)
  (lambda (&rest args)
    (unless (= 2 (length args)) (core-arity-error name args))
    (when *transaction* (raise-clj :state "Prompt operations cannot run in a transaction"))
    (let ((miricl-core::*prompt-rejection-hook* #'prompt-rejection))
      (values (funcall function (first args) (second args))))))

#+miricl
(defun invoke-prompt (body handler)
  (let ((callable (core-function "ifn?")))
    (unless (and (truthy-p (funcall callable body)) (truthy-p (funcall callable handler)))
      (raise-clj :type "Expected a callable prompt body and handler")))
  ;; Preserve the identity of a directly supplied producer. Other IFn
  ;; objects, including Vars and multimethods, use ordinary invocation.
  (miricl:call-with-continuation-prompt
    (if (functionp body) body (lambda (p) (invoke-value-1 body p)))
    (lambda (k request) (invoke-value-2 handler k request))))

#+miricl
(defun run-prompt-body (p suspend bindings before after cleanup)
  (let ((pairs (when bindings (binding-pairs (invoke-value-1 bindings p)))))
    (labels ((finish ()
               (call-with-binding-cells pairs (lambda () (invoke-value-1 cleanup p))))
             (receive (packet)
               (call-with-binding-cells pairs (lambda () (invoke-value-2 after p (car packet)))))
             (start ()
               ;; The macro reads the live operator before evaluating the
               ;; request. A replacement runs normally in the initial scope.
               (let ((site (invoke-value-1 before p)))
                 (unless (and (kindp site :vector) (= 2 (value-count site)))
                   (raise-clj :type "Expected a suspension operator and request"))
                 (let ((operator (value-get site 0)) (request (value-get site 1)))
                   (if (eq operator suspend)
                       (let ((miricl-core::*prompt-rejection-hook* #'prompt-rejection))
                         (miricl-core::%prompt-park p request #'receive))
                       (invoke-value-2 after p (invoke-value-2 operator p request)))))))
      (call-with-var-bindings pairs
        (lambda ()
          (if cleanup (miricl-core::%prompt-protect #'start #'finish) (start)))))))

#+miricl
(defun closed-producer (suspend bindings before after cleanup)
  (unless (and before after) (raise-clj :type "Missing prompt request or receiver"))
  (mapc #'check-reference-callback (list bindings before after cleanup))
  ;; Consume the driver's direct entry before running any callback. An
  ;; ordinary call through a wrapper cannot park that wrapper's stack.
  (let ((self nil))
    (setf self
          (lambda (&rest args)
            (unless (= 1 (length args)) (core-arity-error "prompt-body" args))
            (unless (miricl-core::%prompt-enter self (first args)) (prompt-rejection :control))
            (run-prompt-body (first args) suspend bindings before after cleanup)))))

#+miricl
(let ((suspend (prompt-operation "suspend-to-prompt" #'miricl:suspend-to-prompt)))
  (install-extension "miriclj/call-with-continuation-prompt" '((body handler))
    "Call body with a fresh prompt. Handler receives a scoped one-shot handle and the request."
    (prompt-operation "call-with-continuation-prompt" #'invoke-prompt))
  ;; The marker is a live operator, including in directly linked namespaces.
  (install-extension "miriclj/suspend-to-prompt" '((prompt request))
    "Suspend at the direct site inside prompt-body. Other callers encounter a barrier."
    suspend :redef t)
  (install-extension "miriclj/resume-continuation" '((handle value))
    "Supply one value to the suspended producer and return its result to the handler."
    (prompt-operation "resume-continuation" #'miricl:resume-continuation))
  (install-var "miriclj.internal" "closed-producer"
    (lambda (&rest parts)
      (unless (= 4 (length parts)) (core-arity-error "closed-producer" parts))
      (apply #'closed-producer suspend parts))))

(defvar *tap-state* (make-reference-state))
(defvar *tap-functions* nil)
(defvar *tap-buffer* nil)
(defvar *tap-head* 0)
(defvar *tap-count* 0)
(defvar *tap-running* nil)

(defcore "add-tap" (1 1) (function)
  (with-reference-lock (*tap-state*)
    (pushnew function *tap-functions* :test #'value-equal))
  nil)

(defcore "remove-tap" (1 1) (function)
  (with-reference-lock (*tap-state*)
    (setf *tap-functions* (remove function *tap-functions* :test #'value-equal)))
  nil)

(defun drain-taps ()
  (loop
    (multiple-value-bind (item functions)
        (with-reference-lock (*tap-state*)
          (when (zerop *tap-count*)
            (setf *tap-running* nil)
            (return-from drain-taps nil))
          (let ((item (aref *tap-buffer* *tap-head*)))
            (setf (aref *tap-buffer* *tap-head*) nil
                  *tap-head* (mod (1+ *tap-head*) (length *tap-buffer*)))
            (decf *tap-count*)
            (values item *tap-functions*)))
      (dolist (function functions)
        (handler-case (invoke-value-1 function item) (error () nil))))))

(defcore "tap>" (1 1) (value)
  (with-reference-lock (*tap-state*)
    (unless *tap-buffer* (setf *tap-buffer* (make-array 1024 :initial-element nil)))
    (if (= *tap-count* (length *tap-buffer*)) :false
        (progn
          (unless *tap-running*
            (start-async-thread #'drain-taps "Clojure taps")
            (setf *tap-running* t))
          (setf (aref *tap-buffer* (mod (+ *tap-head* *tap-count*) (length *tap-buffer*))) value)
          (incf *tap-count*)
          t))))
