;;;; Both editors can observe the same function. Change the installed
;;;; definition only at the first subscription and the last removal.
(in-package #:miricl-editor)

(defvar *instrumentation-installed* nil)
(defvar *instrumentation-lock* (miricl-threads:make-lock :name "Editor instrumentation"))
(defvar *watched* (make-hash-table :test 'equal))
(defvar *observing* nil)
(defvar *profile-stack* nil)

(defmacro with-instrumentation (&body body)
  `(miricl-threads:without-interrupts
     (miricl-threads:with-lock-held (*instrumentation-lock*) ,@body)))

(unless *instrumentation-installed*
  (defstruct watch name original dispatcher layers)
  (defstruct layer owner key before after replace meter)
  (defstruct meter (calls 0) (ticks 0) callers)

  (defun watched-symbol (name)
    (cond ((symbolp name) name)
          ((and (consp name) (eq (car name) 'setf) (consp (cdr name))
                (symbolp (second name)) (null (cddr name)))
           (second name))))

  (defun instrumentable-p (name)
    (let* ((symbol (watched-symbol name)) (package (and symbol (symbol-package symbol))))
      ;; In particular, a substring search across all packages must not
      ;; replace the profiler's own locking, dispatch and output functions.
      (and symbol
           (not (and package
                     (member (package-name package)
                             '("COMMON-LISP" "MIRICL" "MIRICL-CORE" "MIRICL-THREADS"
                               "MIRICL-EDITOR" "MIRICL-DEBUGGER" "MIRICL-COMPILER"
                               "SWANK" "SWANK/BACKEND" "SWANK/RPC" "SWANK/GRAY"
                               "SLYNK" "SLYNK-BACKEND" "SLYNK-RPC" "SLYNK-GRAY")
                             :test #'string=)))
           (or (consp name) (not (or (special-operator-p symbol) (macro-function symbol))))
           (fboundp name)
           (not (typep (fdefinition name) 'generic-function)))))

  (defun observe (layer hook data)
    (when hook
      ;; Do not trace calls made by the printer or the hooks themselves.
      (let ((*observing* (layer-owner layer)))
        (funcall hook data))))

  (defun call-watched (watch layers args)
    (if (or *observing* (null layers))
        (apply (watch-original watch) args)
        (let* ((layer (first layers)) (meter (layer-meter layer))
               (start (and meter (get-internal-real-time)))
               (result :exited-non-locally))
          (unwind-protect
               (progn
                 (observe layer (layer-before layer) args)
                 (let ((*profile-stack*
                         (if meter (acons (layer-owner layer) (watch-name watch) *profile-stack*)
                             *profile-stack*)))
                   (values-list
                    (setf result (multiple-value-list
                                  (if (layer-replace layer)
                                      (apply (layer-replace layer) args)
                                      (call-watched watch (rest layers) args)))))))
            (when meter
              (let ((duration (- (get-internal-real-time) start)))
                (with-instrumentation
                  (incf (meter-calls meter))
                  (incf (meter-ticks meter) duration)
                  (when (meter-callers meter)
                    (let ((caller (cdr (assoc (layer-owner layer) *profile-stack*))))
                      (incf (gethash (or caller :other) (meter-callers meter) 0)))))))
            (observe layer (layer-after layer) result)))))

  (defun active-watch (name)
    (let ((watch (and (watched-symbol name) (gethash name *watched*))))
      (when watch
        ;; Never undo a user's DEFUN or FMAKUNBOUND. Even a saved reference
        ;; to the displaced wrapper must release its client callbacks.
        (if (and (fboundp name) (eq (fdefinition name) (watch-dispatcher watch)))
            watch
            (progn (setf (watch-layers watch) nil) (remhash name *watched*) nil)))))

  (defun without-wrappers (object)
    (with-instrumentation
      (let ((watch (if (functionp object)
                       (loop for item being the hash-values of *watched*
                             when (eq object (watch-dispatcher item)) return item)
                       (active-watch object))))
        (if watch (watch-original watch) object))))

  (defun install-watch (name)
    (let* ((original (fdefinition name))
           (watch (make-watch :name name :original original))
           (dispatcher (lambda (&rest args) (call-watched watch (watch-layers watch) args))))
      (miricl-debugger::%inherit-definition original dispatcher)
      (setf (watch-dispatcher watch) dispatcher (fdefinition name) dispatcher)
      (setf (gethash name *watched*) watch)
      watch))

  (defun owned-p (layer owner key)
    (and (eq owner (layer-owner layer)) (or (null key) (eq key (layer-key layer)))))

  (defun add-layer (name layer open-p)
    (or (with-instrumentation
          (when (and (funcall open-p (layer-owner layer)) (instrumentable-p name))
            (when (consp name) (setf name (copy-list name)))
            (let* ((watch (or (active-watch name) (install-watch name)))
                   (old (remove-if (lambda (item) (owned-p item (layer-owner layer) (layer-key layer)))
                                   (watch-layers watch))))
              ;; Publish an immutable chain so an in-flight call finishes
              ;; with the matching AFTER callbacks even on non-local exit.
              (setf (watch-layers watch) (cons layer old))
              (watch-original watch))))
        (let ((*print-circle* t) (*print-level* 4) (*print-length* 8))
          (error "Expected an ordinary user function in an open editor session, got ~S." name))))

  (defun matching-layers (owner key &optional remove name)
    (with-instrumentation
      (let ((matches nil))
        (flet ((match (spec)
                 (let ((watch (active-watch spec)))
                   (when watch
                     (dolist (layer (watch-layers watch))
                       (when (owned-p layer owner key)
                         (push (cons (if (consp spec) (copy-list spec) spec) layer) matches)
                         (when remove
                           (setf (watch-layers watch) (remove layer (watch-layers watch))))))
                     (when (and (null (watch-layers watch)) (active-watch spec))
                       (setf (fdefinition spec) (watch-original watch))
                       (remhash spec *watched*))))))
          (if name (match name)
              (loop for spec being the hash-keys of *watched* do (match spec))))
        matches)))

  (defun trace-line (direction name objects)
    (let ((*print-readably* nil) (*print-circle* t) (*print-level* 5) (*print-length* 12))
      (handler-case (format *trace-output* "~&~A ~S ~S~%" direction name objects)
        (error () (write-line "Trace value could not be printed." *trace-output*)))))

  (setf *instrumentation-installed* t))

(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

;; The trace dialog callbacks may run in a different thread, even one
;; evaluating a form for the other editor. Keep no streams or connections.
(defstruct instruments
  (open-p t)
  (token (miricl-editor::next-id))
  (traces (make-array 16 :adjustable t :fill-pointer 0))
  (active (make-hash-table)) (cursor 0) visitor unfinished
  #+miricl-slynk-build (stickers (make-hash-table))
  #+miricl-slynk-build (recordings (make-array 16 :adjustable t :fill-pointer 0))
  #+miricl-slynk-build breaks
  #+miricl-slynk-build playhead)

(defvar *local-instruments* (make-instruments))
#+miricl-slynk-build
(defvar *sticker-sessions* (list *local-instruments*))

#+miricl-slynk-build
(defun sticker-session (token)
  (with-registry (find token *sticker-sessions* :key #'instruments-token)))

(defun instrumentation ()
  (or (and (instruments-p miricl-editor::*observing*) miricl-editor::*observing*)
      (if *thread-group*
          (with-registry
            (unless (thread-group-open-p *thread-group*)
              (error "The editor session is closed."))
            (or (thread-group-instrumentation *thread-group*)
                (let ((state (make-instruments)))
                  #+miricl-slynk-build (push state *sticker-sessions*)
                  (setf (thread-group-instrumentation *thread-group*) state))))
          *local-instruments*)))

(defun close-instrumentation (group)
  (let ((state (thread-group-instrumentation group)))
    (when state
      (miricl-editor::with-instrumentation (setf (instruments-open-p state) nil))
      (miricl-editor::matching-layers state nil t)
      #+miricl-slynk-build
      (with-registry (setf *sticker-sessions* (delete state *sticker-sessions*)))
      (setf (thread-group-instrumentation group) nil))))

(defun subscriptions (key &optional remove spec)
  (miricl-editor::matching-layers (instrumentation) key remove spec))

(defimplementation wrap (spec indicator &key before after replace)
  (unless (and indicator (symbolp indicator)) (error "Expected a wrapper indicator."))
  (dolist (callback (list before after replace))
    (unless (or (not callback) (functionp callback)
                (and (symbolp callback) (fboundp callback)
                     (not (macro-function callback)) (not (special-operator-p callback))))
      (error "Invalid editor wrapper callback ~S." callback)))
  (miricl-editor::add-layer
   spec (miricl-editor::make-layer :owner (instrumentation) :key indicator
                                  :before before :after after :replace replace)
   #'instruments-open-p))

(defimplementation unwrap (spec indicator)
  (when (and spec indicator) (subscriptions indicator t spec))
  spec)

(defimplementation wrapped-p (spec indicator)
  (and spec indicator (not (null (subscriptions indicator nil spec)))))

(defimplementation toggle-trace (spec)
  (cond ((wrapped-p spec 'ordinary-trace)
         (unwrap spec 'ordinary-trace)
         (format nil "~S is now untraced." spec))
        (t
         (wrap spec 'ordinary-trace
               :before (lambda (args) (miricl-editor::trace-line "Enter" spec args))
               :after (lambda (results) (miricl-editor::trace-line "Return" spec results)))
         (format nil "~S is now traced." spec))))

(defun end-tracing ()
  (length (subscriptions 'ordinary-trace t)))

#+miricl-swank-build
(defimplementation unencapsulated-function (name)
  (miricl-editor::without-wrappers name))

(defun start-profile (name callers)
  (miricl-editor::add-layer
   name (miricl-editor::make-layer
         :owner (instrumentation) :key 'profile
         :meter (miricl-editor::make-meter :callers (when callers (make-hash-table :test 'equal))))
   #'instruments-open-p))

(defimplementation profile (fname) (start-profile fname nil) fname)
(defimplementation profiled-functions () (mapcar #'car (subscriptions 'profile)))
(defimplementation unprofile (fname) (unwrap fname 'profile))

(defimplementation unprofile-all ()
  (subscriptions 'profile t)
  "All functions unprofiled.")

(defimplementation profile-package (package callers-p methods)
  (when methods (error "Individual method profiling is unavailable in miricl."))
  (let ((pkg (find-package package)) (count 0))
    (do-symbols (name pkg)
      (when (and (eq pkg (symbol-package name)) (miricl-editor::instrumentable-p name))
        (start-profile name callers-p)
        (incf count)))
    (format nil "Profiled ~D functions in ~A." count (package-name pkg))))

(defimplementation profile-reset ()
  (dolist (entry (subscriptions 'profile))
    (let ((meter (miricl-editor::layer-meter (cdr entry))))
      (miricl-editor::with-instrumentation
        (setf (miricl-editor::meter-calls meter) 0 (miricl-editor::meter-ticks meter) 0)
        (when (miricl-editor::meter-callers meter)
          (clrhash (miricl-editor::meter-callers meter))))))
  "Reset profiling counters.")

(defimplementation profile-report ()
  (format t "~&Inclusive real time (~D ticks per second)~%" internal-time-units-per-second)
  (dolist (entry (subscriptions 'profile))
    (let ((meter (miricl-editor::layer-meter (cdr entry))))
      (format t "~S  ~D calls  ~D ticks~%" (car entry)
              (miricl-editor::meter-calls meter) (miricl-editor::meter-ticks meter))
      (when (miricl-editor::meter-callers meter)
        (maphash (lambda (name count) (format t "  Profiled caller ~S  ~D calls~%" name count))
                 (miricl-editor::meter-callers meter)))))
  nil)
