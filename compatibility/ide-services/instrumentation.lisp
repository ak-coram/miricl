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
