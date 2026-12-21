;;;; Native miricl threading facilities on the shared Wasm scheduler.
;;;; Public keyword conventions follow APIv2 to support a future library backend.
(in-package #:miricl-threads)

(defun %thread (op &optional a b) (miricl::%%thread op a b))
(defmacro %critical (&body body)
  (let ((old (gensym)))
    (list 'let (list (list old '(%thread 17 1)))
      (list 'unwind-protect (cons 'progn body) (list '%thread 13 old)))))

;; The low mask bit protects scheduler internals. The next bit defers interrupts
;; across explicit waits too. Nested scheduler critical sections retain it.
(defmacro without-interrupts (&body body)
  "Defer asynchronous Lisp interrupts in BODY, restoring the prior mask on exit."
  (list '%thread 19 (list 'function (list* 'lambda nil body)) nil))
(defmacro with-interrupts (&body body)
  "Enable asynchronous Lisp interrupts in BODY, restoring the prior mask on exit."
  (list '%thread 19 (list 'function (list* 'lambda nil body)) t))

(define-condition thread-error (error)
  ((message :initarg :message :reader %message))
  (:report (lambda (c stream) (write-string (%message c) stream))))
(define-condition abnormal-exit (thread-error)
  ((condition :initarg :condition :reader abnormal-exit-condition)
   (thread :initarg :thread :reader abnormal-exit-thread)))
(defun %error (message) (error 'thread-error :message message))

(defstruct (thread (:constructor %new-thread (native name))) native name joiners callback)
(defun threadp (object)
  "Return true if OBJECT is a green thread."
  (thread-p object))
(defun current-thread ()
  "Return the thread running this code."
  (%thread 3 (%thread 0)))
(defun thread-alive-p (thread)
  "Return true while THREAD is running, runnable or waiting."
  (check-type thread thread) (%thread 7 (thread-native thread)))
(defun all-threads ()
  "List the live threads in this Lisp image."
  (%thread 11))
(defun thread-yield ()
  "Give other runnable threads a turn. Return no values."
  (%thread 4) (values))
(defun start-multiprocessing ()
  "Return NIL. Green threads already run under the host scheduler."
  nil)
(defconstant +supports-threads-p+ t
  "True when the runtime supports green threads.")
(defparameter *standard-io-bindings*
  '((*package* . (find-package :cl-user)) (*readtable* . (copy-readtable nil))
    (*read-base* . 10) (*read-default-float-format* . 'single-float)
    (*read-eval* . t) (*read-suppress* . nil)
    (*print-array* . t) (*print-base* . 10) (*print-case* . :upcase)
    (*print-escape* . t) (*print-gensym* . t) (*print-pretty* . nil)
    (*print-circle* . nil) (*print-level* . nil) (*print-length* . nil)
    (*print-lines* . nil) (*print-miser-width* . nil)
    (*print-pprint-dispatch* . (copy-pprint-dispatch nil))
    (*print-radix* . nil) (*print-readably* . t) (*print-right-margin* . nil)
    (*random-state* . (make-random-state t)))
  "Initial bindings for a fresh reader, printer and random state. Use with MAKE-THREAD.")
(defparameter *default-special-bindings* nil
  "Default :INITIAL-BINDINGS for MAKE-THREAD, an alist of special variables and initialization forms.")

(defun %entry (thread function bindings)
  ;; A declining SIGNAL must be able to return, even for an ERROR object.
  ;; The scheduler records a failed outcome only if a transfer actually
  ;; escapes this entry, after the thread's hooks, restarts and cleanups.
  (let ((outcome
          (catch '%thread-exit
            (%thread 16)
            (let ((bindings (remove-duplicates bindings :key #'car :from-end t)))
              (progv (mapcar #'car bindings)
                  (mapcar (lambda (binding) (eval (cdr binding))) bindings)
                (cons (multiple-value-list (funcall function)) nil))))))
    (%finish thread outcome)))
(defun %finish (thread outcome)
  (%critical
    ;; The normal thread exit path also covers destruction, failed initial
    ;; bindings and unhandled conditions. A callback has exactly one owner.
    (when (thread-callback thread)
      (let ((job (thread-callback thread)) (condition (cdr outcome)))
        (cond ((typep condition 'js:javascript-error)
               (miricl::%%javascript 51 job (js:javascript-error-value condition) 1))
              (condition
               (miricl::%%javascript 51 job
                 (handler-case (princ-to-string condition)
                   (serious-condition () "JavaScript callback failed.")) 2))
              (t (miricl::%%javascript 51 job
                   (if (car outcome) (caar outcome) js:+undefined+) nil))))
      (setf (thread-callback thread) nil))
    (%thread 8 (thread-native thread) outcome)
    (dolist (waiter (thread-joiners thread)) (%thread 6 (car waiter) waiter))
    (setf (thread-joiners thread) nil))
  nil)
(defun %host-failed (thread)
  (%finish thread (cons nil (make-condition 'thread-error
    :message "The host terminated the thread with an exception."))))
(defun make-thread (function &key (name "Anonymous thread") (initial-bindings *default-special-bindings*))
  "Schedule FUNCTION with no arguments in a new green thread and return the thread.
INITIAL-BINDINGS pairs special variables with forms evaluated in the new thread."
  (check-type function function)
  (setq name (or name "Anonymous thread"))
  (check-type name string)
  (unless (%thread 14) (%error "This host must enter the asynchronous green-thread driver first."))
  (%start-thread function name initial-bindings nil))
(defun %async-entry (function arguments job)
  ;; Only the async driver admits jobs here.
  (thread-native
    (%start-thread (lambda () (apply function arguments))
                   "JavaScript callback" *default-special-bindings* job)))
(defun %start-thread (function name initial-bindings job)
  (%critical
    (let* ((thread (%new-thread nil name))
           (native (%thread 1 (lambda () (%entry thread function initial-bindings)))))
      (setf (thread-native thread) native (thread-callback thread) job)
      (%thread 2 native thread))))
(defun join-thread (thread)
  "Wait for THREAD and return its values. Signal ABNORMAL-EXIT if it failed."
  (check-type thread thread)
  (when (eq thread (current-thread)) (%error "A thread cannot join itself."))
  (%critical
    ;; A notification belongs to a particular park. The same thread may
    ;; already be inside another wait in an interrupt handler.
    (loop while (thread-alive-p thread) do
      (let ((waiter (list (%thread 0))))
        (unwind-protect
            (progn (push waiter (thread-joiners thread)) (%thread 5 nil waiter))
          (setf (thread-joiners thread) (remove waiter (thread-joiners thread)))))))
  (let ((condition (%thread 10 (thread-native thread))))
    (when condition
      (error 'abnormal-exit :thread thread :condition condition :message "The joined thread exited abnormally.")))
  (values-list (%thread 9 (thread-native thread))))
(defun interrupt-thread (thread function &rest arguments)
  "Queue an application of FUNCTION to ARGUMENTS in the live target THREAD."
  (check-type thread thread)
  (check-type function function)
  (%critical
    (unless (thread-alive-p thread) (%error "Cannot interrupt a terminated thread."))
    (%thread 12 (thread-native thread)
      (if arguments (lambda () (apply function arguments)) function)))
  (values))
(defun destroy-thread (thread)
  "Request that another thread unwind and terminate at its next interrupt point."
  (when (eq thread (current-thread)) (%error "Cannot destroy the current thread."))
  (interrupt-thread thread (lambda ()
    (throw '%thread-exit (cons nil (make-condition 'thread-error :message "Thread was destroyed.")))))
  (values))

(define-condition timeout (serious-condition)
  ((length :initarg :length :reader %timeout-length))
  (:report "A thread timeout occurred."))
(defun %call-with-timeout (seconds function)
  (check-type seconds (real 0 *))
  (let* ((owner (current-thread)) (active t)
         (timer (make-thread (lambda ()
           (sleep seconds)
           (interrupt-thread owner (lambda () (when active (error 'timeout :length seconds)))))
           :name "Timeout")))
    (unwind-protect (funcall function)
      (%critical (setq active nil)
        (when (thread-alive-p timer) (destroy-thread timer))))))
(defmacro with-timeout ((seconds) &body body)
  "Run BODY with a timer that signals TIMEOUT in this thread after SECONDS."
  (list '%call-with-timeout seconds (cons 'lambda (cons nil body))))

(defstruct (lock (:constructor %new-lock (name recursive))) name recursive owner (depth 0) waiters)
(defun lockp (object)
  "Return true for a nonrecursive lock."
  (and (lock-p object) (not (lock-recursive object))))
(defun recursive-lock-p (object)
  "Return true for a lock its owner may acquire repeatedly."
  (and (lock-p object) (lock-recursive object)))
(deftype recursive-lock () '(and lock (satisfies recursive-lock-p)))
(defun make-lock (&key name)
  "Create an unlocked, nonrecursive lock with an optional diagnostic NAME."
  (check-type name (or null string))
  (%new-lock name nil))
(defun make-recursive-lock (&key name)
  "Create a lock whose owner may acquire it more than once."
  (check-type name (or null string))
  (%new-lock name t))
(defun %deadline (timeout)
  (when timeout
    (check-type timeout (real 0 *))
    (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
(defun %remaining (deadline)
  (when deadline (max 0 (/ (- deadline (get-internal-real-time)) internal-time-units-per-second))))
(defun acquire-lock (lock &key (wait t) timeout)
  "Take LOCK and return true. Return NIL if unavailable with WAIT false or TIMEOUT expired."
  (check-type lock (satisfies lockp))
  (%acquire-lock lock wait timeout))
(defun %acquire-lock (lock wait-p timeout)
  (let ((deadline (%deadline timeout)) (me (current-thread)))
    (%critical
      (loop
        (when (or (null (lock-owner lock)) (and (eq (lock-owner lock) me) (lock-recursive lock)))
          (setf (lock-owner lock) me)
          (setf (lock-depth lock) (1+ (lock-depth lock)))
          (return t))
        (when (eq (lock-owner lock) me) (%error "The current thread already owns this nonrecursive lock."))
        (unless wait-p (return nil))
        (when (and deadline (zerop (%remaining deadline))) (return nil))
        (let ((waiter (list (thread-native me))))
          (unwind-protect
              (progn (push waiter (lock-waiters lock))
                (%thread 5 (%remaining deadline) waiter))
            (setf (lock-waiters lock) (remove waiter (lock-waiters lock)))))))))
(defun release-lock (lock)
  "Release a nonrecursive LOCK owned by the current thread."
  (check-type lock (satisfies lockp))
  (%release-lock lock))
(defun %release-lock (lock)
  (%critical
    (unless (eq (lock-owner lock) (current-thread)) (%error "Only the owning thread may release a lock."))
    (setf (lock-depth lock) (1- (lock-depth lock)))
    (when (zerop (lock-depth lock))
      (setf (lock-owner lock) nil)
      (dolist (waiter (lock-waiters lock)) (%thread 6 (car waiter) waiter))))
  lock)
(defun acquire-recursive-lock (lock &key (wait t) timeout)
  "Acquire LOCK or increment its nesting depth. Return NIL if the wait expires."
  (check-type lock recursive-lock)
  (%acquire-lock lock wait timeout))
(defun release-recursive-lock (lock)
  "Release one acquisition of LOCK. The last release lets another thread acquire it."
  (check-type lock recursive-lock)
  (%release-lock lock))
(defun %lock-form (place timeout body acquire release)
  (let ((lock (gensym)))
    (list 'let (list (list lock place))
      (list 'when (list acquire lock :wait t :timeout timeout)
        (list 'unwind-protect (cons 'locally body) (list release lock))))))
(defmacro with-lock-held ((place &key timeout) &body body)
  "Acquire the lock in PLACE, run BODY and release it on exit. Skip BODY on timeout."
  (%lock-form place timeout body 'acquire-lock 'release-lock))
(defmacro with-recursive-lock-held ((place &key timeout) &body body)
  "Run BODY with one acquisition of the recursive lock in PLACE. Skip BODY on timeout."
  (%lock-form place timeout body 'acquire-recursive-lock 'release-recursive-lock))

(defstruct (condition-variable (:constructor %new-condition-variable (name))) name waiters)
(defun make-condition-variable (&key name)
  "Create a condition variable for threads waiting on a shared predicate."
  (check-type name (or null string))
  (%new-condition-variable name))
(defun condition-wait (condition-variable lock &key timeout)
  "Release LOCK, wait for a notification and reacquire LOCK before returning.
Return true on notification or NIL on timeout. Recheck the predicate under LOCK."
  (check-type condition-variable condition-variable)
  (check-type lock (satisfies lockp))
  (let ((deadline (%deadline timeout)) (me (current-thread)) (notified nil))
    (%critical
      (unless (and (eq (lock-owner lock) me) (= (lock-depth lock) 1))
        (%error "CONDITION-WAIT requires a lock held exactly once by the calling thread."))
      (let ((waiter (list (thread-native me))))
        (setf (condition-variable-waiters condition-variable)
          (append (condition-variable-waiters condition-variable) (list waiter)))
        (release-lock lock)
        (unwind-protect
            (progn (%thread 5 (%remaining deadline) waiter) (setq notified (cdr waiter)))
          (setf (condition-variable-waiters condition-variable)
            (remove waiter (condition-variable-waiters condition-variable)))
          (acquire-lock lock :wait t))))
    notified))
(defun condition-notify (condition-variable)
  "Wake one thread waiting on CONDITION-VARIABLE, if any."
  (check-type condition-variable condition-variable)
  (%critical
    (let ((waiter (car (condition-variable-waiters condition-variable))))
      (setf (condition-variable-waiters condition-variable)
        (cdr (condition-variable-waiters condition-variable)))
      (when waiter (setf (cdr waiter) t) (%thread 6 (car waiter) waiter))))
  nil)
(defun condition-broadcast (condition-variable)
  "Wake all threads currently waiting on CONDITION-VARIABLE."
  (check-type condition-variable condition-variable)
  (%critical
    (loop while (condition-variable-waiters condition-variable) do (condition-notify condition-variable)))
  nil)

(defstruct (semaphore (:constructor %new-semaphore (name count lock condition))) name count lock condition)
(defun semaphorep (object)
  "Return true if OBJECT is a semaphore."
  (semaphore-p object))
(defun make-semaphore (&key name (count 0))
  "Create a semaphore with COUNT permits, initially zero by default."
  (check-type name (or null string))
  (check-type count (integer 0 *))
  (%new-semaphore name count (make-lock) (make-condition-variable)))
(defun signal-semaphore (semaphore &key (count 1))
  "Add COUNT permits to SEMAPHORE and notify waiting threads."
  (check-type semaphore semaphore)
  (check-type count (integer 0 *))
  ;; A synchronous host callback may signal a semaphore, but cannot park
  ;; waiting for its lock. Never yield with the private lock held.
  (%critical
    (with-lock-held ((semaphore-lock semaphore))
      (setf (semaphore-count semaphore) (+ (semaphore-count semaphore) count))
      (condition-broadcast (semaphore-condition semaphore))))
  t)
(defun wait-on-semaphore (semaphore &key timeout)
  "Wait for and consume one permit. Return true on success or NIL on timeout."
  (check-type semaphore semaphore)
  (let ((deadline (%deadline timeout)))
    (%critical
      (with-lock-held ((semaphore-lock semaphore))
        (loop while (zerop (semaphore-count semaphore)) do
          (when (and deadline (zerop (%remaining deadline))) (return-from wait-on-semaphore nil))
          (condition-wait (semaphore-condition semaphore) (semaphore-lock semaphore)
            :timeout (%remaining deadline)))
        (setf (semaphore-count semaphore) (1- (semaphore-count semaphore))) t))))

;; A Wasm32 counter. Scheduling is suppressed across read/modify/write;
;; Lisp objects still live in the common WasmGC heap, without shared memory.
(defstruct (atomic-integer (:constructor %new-atomic-integer (cell))) cell)
(defconstant %atomic-integer-mask (1- (ash 1 32)))
(defun make-atomic-integer (&key (value 0))
  "Create an unsigned 32-bit atomic counter initialized to VALUE."
  (check-type value (unsigned-byte 32))
  (%new-atomic-integer value))
(defun atomic-integer-value (integer)
  "Read the unsigned 32-bit value of the atomic counter."
  (check-type integer atomic-integer)
  (atomic-integer-cell integer))
(defun (setf atomic-integer-value) (value integer)
  "Store the unsigned 32-bit VALUE in the atomic counter."
  (check-type integer atomic-integer)
  (check-type value (unsigned-byte 32))
  (%critical (setf (atomic-integer-cell integer) value)))
(defun atomic-integer-compare-and-swap (integer old new)
  "Atomically store NEW if the counter equals OLD. Return true if the comparison succeeded."
  (check-type integer atomic-integer)
  (check-type old (unsigned-byte 32))
  (check-type new (unsigned-byte 32))
  (%critical
    (when (= (atomic-integer-cell integer) old)
      (setf (atomic-integer-cell integer) new) t)))
(defun atomic-integer-incf (integer &optional (delta 1))
  "Add DELTA atomically and return the new value modulo 2^32."
  (check-type integer atomic-integer)
  (check-type delta (unsigned-byte 32))
  (%critical (setf (atomic-integer-cell integer)
    (logand %atomic-integer-mask (+ (atomic-integer-cell integer) delta)))))
(defun atomic-integer-decf (integer &optional (delta 1))
  "Subtract DELTA atomically and return the new value modulo 2^32."
  (check-type integer atomic-integer)
  (check-type delta (unsigned-byte 32))
  (%critical (setf (atomic-integer-cell integer)
    (logand %atomic-integer-mask (- (atomic-integer-cell integer) delta)))))

;; Condition readers and structure accessors are generated by their defining forms.
(setf (documentation 'thread-error 'type) "A thread or synchronization operation failed."
      (documentation 'abnormal-exit 'type)
      "JOIN-THREAD signaled that the target thread did not return normally."
      (documentation 'abnormal-exit-condition 'function)
      "Return the condition that caused the thread to exit."
      (documentation 'abnormal-exit-thread 'function) "Return the thread that exited abnormally."
      (documentation 'thread 'type) "A green thread sharing the Lisp image with its peers."
      (documentation 'thread-name 'function) "Return the diagnostic name of a thread."
      (documentation '(setf thread-name) 'function) "Set the diagnostic name of a thread."
      (documentation 'timeout 'type) "The time limit established by WITH-TIMEOUT expired."
      (documentation 'lock 'type) "A mutual exclusion lock owned by at most one thread."
      (documentation 'lock-name 'function) "Return the diagnostic name of a lock."
      (documentation '(setf lock-name) 'function) "Set the diagnostic name of a lock."
      (documentation 'recursive-lock 'type)
      "A lock its owner can acquire repeatedly, releasing once per acquisition."
      (documentation 'condition-variable 'type)
      "A wait queue for threads checking a predicate under a lock."
      (documentation 'condition-variable-p 'function)
      "Return true if OBJECT is a condition variable."
      (documentation 'semaphore 'type) "A counter of permits shared by waiting threads."
      (documentation 'semaphore-name 'function) "Return the diagnostic name of a semaphore."
      (documentation '(setf semaphore-name) 'function) "Set the diagnostic name of a semaphore."
      (documentation 'semaphore-count 'function) "Return the number of available permits."
      (documentation '(setf semaphore-count) 'function)
      "Replace the permit count directly. Use SIGNAL-SEMAPHORE to wake waiters."
      (documentation 'atomic-integer 'type) "An unsigned 32-bit counter with atomic updates."
      (documentation 'atomic-integer-p 'function) "Return true if OBJECT is an atomic counter.")

(%thread 2 (%thread 0) (%new-thread (%thread 0) "Main thread"))
(pushnew :miricl-threads *features*)
