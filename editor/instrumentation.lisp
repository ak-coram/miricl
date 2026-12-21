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
