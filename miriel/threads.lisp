;;;; Elisp threads share one Lisp heap and use miricl's green scheduler.
(in-package #:miriel)

;; The host can deliver successive input events on different callback
;; threads. They all represent the same logical main thread. Only live
;; children need a scheduler handle, never the main thread in the image.
(defstruct el-thread name context disposition native started pending blocker result)
(defvar *el-main-thread* (make-el-thread))
(defvar *el-thread* *el-main-thread*)
(defvar *el-children* nil)
(defvar *el-last-thread-error* nil)
(defvar *el-thread-event-handler* nil)
(defvar *el-thread-events* nil)
(el-defvar (el-intern "main-thread") *el-main-thread*)
(setf (gethash 'el-thread *el-struct-types*) (el-intern "thread"))
(let ((killed (el-intern "thread-buffer-killed")))
  (el-put killed (el-intern "error-conditions") (list killed (el-intern "error")))
  (el-put killed (el-intern "error-message") "Thread's current buffer killed"))

(defun el-check-thread (thread)
  (unless (el-thread-p thread) (el-wrong-type "threadp" thread))
  thread)

;; Editors may supply a wrapper for the initial per-thread bindings.
(defun el-thread-invoke (function)
  (let ((*el-match-data* nil) (*el-match-buffer* nil))
    (miricl-threads:with-interrupts (el-funcall function))))
(defvar *el-thread-runner* #'el-thread-invoke)

(defun el-thread-run (thread function mode)
  (miricl-threads:without-interrupts
    (let ((*el-thread* thread) (*el-evaluation-mode* mode))
      (unwind-protect
           (handler-case
               (progn
                 (setf (el-thread-started thread) t)
                 (when (el-thread-pending thread) (el-signal (el-thread-pending thread)))
                 (setf (el-thread-result thread)
                       (funcall *el-thread-runner* function)))
             (elisp-error (c) (setq *el-last-thread-error* (el-error-descriptor c))))
        (setf (el-thread-native thread) nil (el-thread-context thread) nil
              *el-children* (delete thread *el-children*))))))

(defun el-thread-check-name (name)
  (when (and name (not (el-string-p name))) (el-wrong-type "stringp" name))
  name)

(def-el "make-thread" (function &optional name buffer-disposition)
  (el-thread-check-name name)
  (let ((thread (make-el-thread :name name :disposition buffer-disposition))
        (mode *el-evaluation-mode*))
    (miricl-threads:without-interrupts
      (setf (el-thread-context thread) (el-thread-context *el-thread*)
            (el-thread-native thread)
            (miricl-threads:make-thread (lambda () (el-thread-run thread function mode))
                                        :name (when (stringp name) name) :initial-bindings nil))
      (push thread *el-children*))
    thread))

(el-primitives ("threadp" (object) el-thread-p))
(def-el "current-thread" () *el-thread*)
(def-el "thread-name" (thread) (el-thread-name (el-check-thread thread)))
(def-el "thread--blocker" (thread) (el-thread-blocker (el-check-thread thread)))
(def-el "thread-live-p" (thread)
  (or (eq thread *el-main-thread*) (not (null (el-thread-native (el-check-thread thread))))))
(def-el "all-threads" ()
  (miricl-threads:without-interrupts (cons *el-main-thread* (reverse *el-children*))))
(def-el "thread-yield" () (miricl-threads:thread-yield) nil)
(def-el "thread-last-error" (&optional cleanup)
  (miricl-threads:without-interrupts
    (prog1 *el-last-thread-error* (when cleanup (setq *el-last-thread-error* nil)))))

(def-el "thread-join" (thread)
  (when (eq thread *el-thread*) (el-error "Cannot join current thread"))
  (let ((native (el-thread-native (el-check-thread thread)))
        (pending (el-thread-pending thread)))
    (when (or native (eq thread *el-main-thread*))
      (unwind-protect
           (progn
             (setf (el-thread-blocker *el-thread*) thread)
             (if native (miricl-threads:join-thread native)
                 ;; The main thread lives until shutdown. A child waiting on
                 ;; it can still be interrupted with thread-signal.
                 (miricl-threads:wait-on-semaphore (miricl-threads:make-semaphore))))
        (setf (el-thread-blocker *el-thread*) nil)))
    (when pending (el-signal pending))
    (el-thread-result thread)))

(defun el-thread-interrupt (thread descriptor &optional before)
  ;; A signal sent before the child establishes its error handler
  ;; must be delivered inside that handler, not in the scheduler entry.
  (setf (el-thread-pending thread) descriptor)
  (when (el-thread-started thread)
    (miricl-threads:interrupt-thread
     (el-thread-native thread)
     (lambda ()
       (when before (funcall before))
       (let ((pending (el-thread-pending thread)))
         (when pending
           (setf (el-thread-pending thread) nil)
           (el-signal pending)))))))

(defun el-thread-events-p ()
  (and *el-thread-events* (eq *el-thread* *el-main-thread*)))

(defun el-dispatch-thread-events ()
  ;; A child can post another event while the previous handler runs.
  ;; Leave subsequent events queued if the handler exits nonlocally.
  (loop while (el-thread-events-p)
        do (funcall *el-thread-event-handler*
                    (miricl-threads:without-interrupts (pop *el-thread-events*)))))

(def-el "thread-signal" (thread error-symbol data)
  (el-check-thread thread)
  (el-check-symbol error-symbol)
  (el-list-length data)
  (cond ((eq thread *el-thread*) (el-funcall (el-intern "signal") error-symbol data))
        ((eq thread *el-main-thread*)
         (if *el-thread-event-handler*
             (let ((event (list (el-intern "thread-event") *el-thread* error-symbol data)))
               (miricl-threads:without-interrupts
                 (setq *el-thread-events* (nconc *el-thread-events* (list event)))))
             ;; Standalone miriel has no editor event loop.
             (el-funcall (el-intern "message") "Error %s: %S" *el-thread* (list error-symbol data))))
        (t (miricl-threads:without-interrupts
             (when (el-thread-native thread)
               (el-thread-interrupt thread (cons error-symbol data))))))
  nil)

(def-el "thread-buffer-disposition" (thread)
  (el-thread-disposition (el-check-thread thread)))
(def-el "thread-set-buffer-disposition" (thread value)
  (when (and value (eq thread *el-main-thread*)) (el-wrong-type "null" value))
  (setf (el-thread-disposition (el-check-thread thread)) value))

;; The native condition API requires a nonrecursive lock. Hold its gate
;; only for ownership transitions and the atomic release/wait/reacquire.
;; Recursion belongs to the logical Elisp thread and survives a wait.
(defstruct el-mutex name owner (depth 0) (gate (miricl-threads:make-lock))
  (available (miricl-threads:make-condition-variable)))
(defstruct el-condition-variable mutex name (native (miricl-threads:make-condition-variable)))
(setf (gethash 'el-mutex *el-struct-types*) (el-intern "mutex")
      (gethash 'el-condition-variable *el-struct-types*) (el-intern "condition-variable"))

(defun el-check-mutex (mutex)
  (unless (el-mutex-p mutex) (el-wrong-type "mutexp" mutex))
  mutex)
(defun el-check-condition (cv)
  (unless (el-condition-variable-p cv) (el-wrong-type "condition-variable-p" cv))
  cv)
(defun el-owned-mutex (mutex)
  (unless (eq (el-mutex-owner mutex) *el-thread*) (el-error "Mutex not held by current thread")))

(defun el-wait (mutex condition blocker)
  (unwind-protect
       (progn
         (setf (el-thread-blocker *el-thread*) blocker)
         (miricl-threads:with-interrupts
           (miricl-threads:condition-wait condition (el-mutex-gate mutex))))
    (setf (el-thread-blocker *el-thread*) nil)))

(defun el-release-mutex (mutex)
  (setf (el-mutex-owner mutex) nil (el-mutex-depth mutex) 0)
  (miricl-threads:condition-broadcast (el-mutex-available mutex)))

(el-primitives ("mutexp" (object) el-mutex-p)
               ("condition-variable-p" (object) el-condition-variable-p))
(def-el "make-mutex" (&optional name) (make-el-mutex :name (el-thread-check-name name)))
(def-el "mutex-name" (mutex) (el-mutex-name (el-check-mutex mutex)))
(def-el "mutex-lock" (mutex)
  (el-check-mutex mutex)
  (miricl-threads:without-interrupts
    (miricl-threads:with-lock-held ((el-mutex-gate mutex))
      (loop while (and (el-mutex-owner mutex) (not (eq (el-mutex-owner mutex) *el-thread*)))
            do (el-wait mutex (el-mutex-available mutex) mutex))
      (setf (el-mutex-owner mutex) *el-thread*)
      (incf (el-mutex-depth mutex))))
  nil)
(def-el "mutex-unlock" (mutex)
  (el-check-mutex mutex)
  (miricl-threads:without-interrupts
    (miricl-threads:with-lock-held ((el-mutex-gate mutex))
      (el-owned-mutex mutex)
      (when (zerop (decf (el-mutex-depth mutex))) (el-release-mutex mutex))))
  nil)

(def-el "make-condition-variable" (mutex &optional name)
  (make-el-condition-variable :mutex (el-check-mutex mutex) :name (el-thread-check-name name)))
(def-el "condition-mutex" (cond) (el-condition-variable-mutex (el-check-condition cond)))
(def-el "condition-name" (cond) (el-condition-variable-name (el-check-condition cond)))

(defun el-condition-change (cv wait all)
  (let* ((mutex (el-condition-variable-mutex (el-check-condition cv)))
         (native (el-condition-variable-native cv)) (gate (el-mutex-gate mutex)))
    (miricl-threads:without-interrupts
      (miricl-threads:with-lock-held (gate)
        (el-owned-mutex mutex)
        (let ((depth (el-mutex-depth mutex)))
          (el-release-mutex mutex)
          (unwind-protect
               (cond (wait (el-wait mutex native cv))
                     (all (miricl-threads:condition-broadcast native))
                     (t (miricl-threads:condition-notify native)))
            ;; Even a signaled wait must restore ownership before the
            ;; caller's with-mutex cleanup releases its acquisition.
            (loop while (el-mutex-owner mutex)
                  do (miricl-threads:condition-wait (el-mutex-available mutex) gate))
            (setf (el-mutex-owner mutex) *el-thread* (el-mutex-depth mutex) depth))))))
  nil)
(def-el "condition-wait" (cond) (el-condition-change cond t nil))
(def-el "condition-notify" (cond &optional all) (el-condition-change cond nil all))

(el-provide (el-intern "threads"))
