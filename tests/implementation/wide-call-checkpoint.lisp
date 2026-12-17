(in-package :cl-user)

(defvar *thread-wide-fired* nil)
(defvar *thread-wide-owner* :outside)

(defun thread-wide-call-at-checkpoint (arm held)
  (declare (optimize (debug 1)))
  ;; An earlier delivery changes BEFORE. A later delivery leaves the first
  ;; value returned by the selected worker false.
  (funcall arm)
  (let ((before *thread-wide-fired*))
    (values before (multiple-value-list (funcall held :first nil :third :fourth :last)))))

(defun thread-grouped-call-at-checkpoint (arm held)
  (declare (optimize (debug 1)))
  (funcall arm)
  (let ((before *thread-wide-fired*))
    (values before (multiple-value-list
                     (multiple-value-call held (values :first nil) (values)
                       (values :third :fourth :last))))))

(defun thread-wide-before (a b c d e)
  (declare (ignore c d) (optimize (debug 0)))
  (values *thread-wide-fired* *thread-wide-owner* :before a b e))

(defun thread-wide-after (a b c d e)
  (declare (ignore c d) (optimize (debug 0)))
  (values *thread-wide-fired* *thread-wide-owner* :after a b e))

(defun run-thread-wide-call-checkpoint (caller)
  (let ((saved #'thread-wide-before) (replacement #'thread-wide-after))
    (unwind-protect
         (loop for use-symbol in '(nil t) always
           (let* ((*thread-wide-owner* :caller)
                  (*thread-wide-fired* nil)
                  (held (if use-symbol 'thread-wide-designator saved)))
             (setf (symbol-function 'thread-wide-designator) saved)
             (multiple-value-bind (before results)
                 (funcall caller
                   (lambda ()
                     (miricl-threads:without-interrupts
                       (miricl-threads:interrupt-thread (miricl-threads:current-thread)
                         (lambda ()
                           (setf *thread-wide-fired* t
                                 (symbol-function 'thread-wide-designator) replacement)
                           (let ((*thread-wide-owner* :interrupt))
                             (values :callback *thread-wide-owner*))))))
                   held)
               (and (not before)
                    *thread-wide-fired*
                    (eq (symbol-function 'thread-wide-designator) replacement)
                    (eq *thread-wide-owner* :caller)
                    (equal results (list t :caller (if use-symbol :after :before) :first nil :last))))))
      (fmakunbound 'thread-wide-designator))))

(defun check-thread-binding-restore ()
  ;; A queued interrupt sees the innermost binding. Leaving the PROGV
  ;; must recover the mutated enclosing cell, including after a throw.
  (let ((*thread-wide-owner* :caller) (seen nil))
    (and (eq :done
             (catch 'finished
               (setq *thread-wide-owner* :changed)
               (progv '(*thread-wide-owner*) '(:shadow)
                 (miricl-threads:without-interrupts
                   (miricl-threads:interrupt-thread
                    (miricl-threads:current-thread)
                    (lambda ()
                      (setq seen *thread-wide-owner*)
                      (makunbound '*thread-wide-owner*))))
                 (miricl-threads:thread-yield)
                 (when (and (eq seen :shadow) (not (boundp '*thread-wide-owner*)))
                   (throw 'finished :done)))))
         (eq *thread-wide-owner* :changed))))

(defun check-thread-wide-call-checkpoint ()
  (and (run-thread-wide-call-checkpoint #'thread-wide-call-at-checkpoint)
       (run-thread-wide-call-checkpoint #'thread-grouped-call-at-checkpoint)
       (check-thread-binding-restore)
       (eq *thread-wide-owner* :outside)
       (not *thread-wide-fired*)))
