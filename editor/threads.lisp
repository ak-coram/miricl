;;;; This file is compiled once per backend. Each backend owns its ID
;;;; namespace, sentinel registration and initial bindings. Connections
;;;; within it have separate thread groups.
(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defstruct thread-group (open-p t) browser instrumentation)
(defvar *thread-group* nil)
(defvar *editor-thread* nil)
(defvar *next-editor-id* 0)
(defvar *editor-threads* nil)
(defvar *named-threads* nil)
(defvar *initial-bindings* nil)
(defvar *registry-lock* (miricl-threads:make-lock :name "Editor threads"))

(defstruct editor-thread
  id native group
  (lock (miricl-threads:make-lock :name "Editor mailbox"))
  (notify (miricl-threads:make-condition-variable))
  (version 0) messages waiting)

(defmethod print-object ((thread editor-thread) stream)
  (print-unreadable-object (thread stream :type t)
    (princ (editor-thread-id thread) stream)))

(defmacro with-registry (&body body)
  `(miricl-threads:without-interrupts
     (miricl-threads:with-lock-held (*registry-lock*) ,@body)))

(defun live-thread-p (thread)
  (and (editor-thread-p thread)
       (miricl-threads:thread-alive-p (editor-thread-native thread))))

(defun retire-dead-threads ()
  ;; A failed initial binding exits before the worker's UNWIND-PROTECT.
  ;; Check under the registry lock before counting or returning workers.
  (setf *editor-threads* (delete-if-not #'live-thread-p *editor-threads*)
        *named-threads* (delete-if-not #'live-thread-p *named-threads* :key #'cdr)))

(defun unregister-thread-locked (thread)
  (setf *editor-threads* (delete thread *editor-threads*)
        *named-threads* (delete thread *named-threads* :key #'cdr)))

(defun remove-thread (thread)
  (with-registry (unregister-thread-locked thread))
  (miricl-threads:with-lock-held ((editor-thread-lock thread))
    (setf (editor-thread-messages thread) nil)))

(defun register-native-thread (native)
  (with-registry
    (or (find native *editor-threads* :key #'editor-thread-native)
        (let ((thread (make-editor-thread :id (incf *next-editor-id*) :native native)))
          (push thread *editor-threads*)
          thread))))

(defimplementation current-thread ()
  (or *editor-thread* (register-native-thread (miricl-threads:current-thread))))

(defimplementation thread-id (thread)
  (editor-thread-id thread))

(defimplementation thread-alive-p (thread)
  (live-thread-p thread))

(defimplementation thread-name (thread)
  (miricl-threads:thread-name (editor-thread-native thread)))

(defimplementation thread-status (thread)
  (cond ((not (live-thread-p thread)) "Finished")
        ((editor-thread-waiting thread) "Waiting for a message")
        (t "Alive")))

(defimplementation all-threads ()
  ;; Only the threads belonging to this client may be selected by ID.
  (unless *thread-group*
    (mapc #'register-native-thread (miricl-threads:all-threads)))
  (with-registry
    (retire-dead-threads)
    (loop for thread in *editor-threads*
          when (or (null *thread-group*) (eq *thread-group* (editor-thread-group thread)))
            collect thread)))

(defimplementation find-thread (id)
  (find id (all-threads) :key #'editor-thread-id))

(defimplementation set-default-initial-binding (var form)
  (with-registry
    (setf *initial-bindings* (acons var form (remove var *initial-bindings* :key #'car))))
  var)

(defimplementation spawn (fn &key name)
  (let* ((group *thread-group*)
         (thread (make-editor-thread :group group))
         (bindings (append *initial-bindings*
                           '((*print-readably* . nil) (*debugger-hook* . nil)
                             (+) (++) (+++) (*) (**) (***) (/) (//) (///) (-))
                           miricl-threads:*default-special-bindings*
                           miricl-threads:*standard-io-bindings*)))
    (flet ((run ()
             (let ((*thread-group* group) (*editor-thread* thread))
               (unwind-protect
                    ;; Wait for the creator to publish the ID and native handle.
                    (when (with-registry (or (null group) (thread-group-open-p group)))
                      (funcall fn))
                 (remove-thread thread)))))
      (or (with-registry
            (retire-dead-threads)
            (when (or (null group)
                      (and (thread-group-open-p group)
                           (< (count group *editor-threads* :key #'editor-thread-group) 64)))
              (setf (editor-thread-id thread) (incf *next-editor-id*)
                    (editor-thread-native thread)
                    (miricl-threads:make-thread #'run :name name :initial-bindings bindings))
              (push thread *editor-threads*)
              thread))
          (error "Editor connection is closed or has too many active threads.")))))

(defimplementation register-thread (name thread)
  (with-registry
    (setf *named-threads* (delete name *named-threads* :key #'car))
    (when thread (push (cons name thread) *named-threads*)))
  thread)

(defimplementation find-registered (name)
  (let ((thread (with-registry (cdr (assoc name *named-threads*)))))
    (and (live-thread-p thread) thread)))

(defimplementation interrupt-thread (thread fn)
  (miricl-threads:interrupt-thread (editor-thread-native thread) fn))

(defimplementation kill-thread (thread)
  (when (and (editor-thread-p thread)
             (not (eq (editor-thread-native thread) (miricl-threads:current-thread))))
    ;; Destruction can interrupt the reader as it enters REMOVE-THREAD,
    ;; or a new worker before it has installed its cleanup. Retire both
    ;; registrations when queuing cancellation. Normal cleanup can repeat
    ;; this after unwinding and still owns the mailbox.
    (with-registry
      (when (live-thread-p thread)
        (miricl-threads:destroy-thread (editor-thread-native thread)))
      (unregister-thread-locked thread)))
  (values))

(defun stop-thread-group (group)
  (let ((threads (with-registry
                   (setf (thread-group-open-p group) nil
                         (thread-group-browser group) nil)
                   (loop for thread in *editor-threads*
                         when (eq group (editor-thread-group thread)) collect thread))))
    (mapc #'kill-thread threads)
    (close-instrumentation group)))

(defimplementation send (thread object)
  (when (live-thread-p thread)
    (let ((limit (if (and (consp object)
                          (member (car object) '(:emacs-rex :emacs-channel-send))) 128 160)))
      (unless (miricl-threads:without-interrupts
                (miricl-threads:with-lock-held ((editor-thread-lock thread))
                  (when (< (length (editor-thread-messages thread)) limit)
                    ;; Use a fresh cell even for repeated messages and NIL.
                    (setf (editor-thread-messages thread)
                          (nconc (editor-thread-messages thread) (list (list object))))
                    (incf (editor-thread-version thread))
                    (miricl-threads:condition-notify (editor-thread-notify thread))
                    t)))
        (error "Too many pending messages for editor thread ~D." (editor-thread-id thread)))))
  object)

(defimplementation wake-thread (thread)
  ;; Called from an interrupt in the waiting thread, possibly while the
  ;; thread owns its own mailbox lock.
  (miricl-threads:condition-notify (editor-thread-notify thread)))

(defimplementation receive-if (predicate &optional timeout)
  (let* ((thread (current-thread))
         (lock (editor-thread-lock thread))
         (deadline (miricl-editor:deadline timeout)))
    (loop
      (check-editor-interrupts)
      (multiple-value-bind (version messages)
          (miricl-threads:with-lock-held (lock)
            (values (editor-thread-version thread) (copy-list (editor-thread-messages thread))))
        ;; A predicate may call back into the editor. Revalidate the snapshot
        ;; before consuming its first matching message.
        (let ((found (find-if predicate messages :key #'car)))
          (miricl-threads:with-lock-held (lock)
            (when (= version (editor-thread-version thread))
              (cond (found
                     (miricl-threads:without-interrupts
                       (setf (editor-thread-messages thread)
                             (delete found (editor-thread-messages thread) :count 1))
                       (incf (editor-thread-version thread)))
                     (return (car found)))
                    (t
                     (let ((left (miricl-editor:seconds-remaining deadline)))
                       (when (and left (zerop left)) (return (values nil t)))
                       ;; Recheck pending interrupts even if WAKE-THREAD ran
                       ;; immediately before registration with CONDITION-WAIT.
                       (setf (editor-thread-waiting thread) t)
                       (unwind-protect
                            (miricl-threads:condition-wait
                             (editor-thread-notify thread) lock :timeout (min 1 (or left 1)))
                         (setf (editor-thread-waiting thread) nil))))))))))))
