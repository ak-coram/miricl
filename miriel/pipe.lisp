;;;; Process objects for Lisp-driven connections. The editor owns the
;;;; buffers and markers. Neither endpoint spawns a child or opens a tty.
(in-package #:miriel)

(defstruct el-process name pipe buffer mark status command query filter sentinel plist)
(setf (gethash 'el-process *el-struct-types*) (el-intern "process"))
(el-defvar (el-intern "delete-exited-processes") t)
(el-defvar (el-intern "process-error-pause-time") 1)
(defvar *el-processes* nil)
(defvar *el-attach-process* nil)
(defvar *el-buffer-process* nil)
(defvar *el-process-output* nil)

(setf (gethash 'el-process *el-order-keys*) #'el-process-name)

(setf (gethash 'el-process *el-object-printers*)
      (lambda (process out noescape)
        (if noescape (write-string (el-process-name process) out)
            (format out "#<process ~A>" (el-process-name process)))))

(defun el-check-process (object)
  (if (el-process-p object) object (el-wrong-type "processp" object)))

(defun el-get-process (name)
  (cond ((el-process-p name) name)
        ((el-string-p name)
         (find (el-string name) *el-processes* :key #'el-process-name :test #'equal))
        (t (el-wrong-type "stringp" name))))

(defun el-resolve-process (object)
  ;; A process name takes precedence over a buffer name. Nil means the
  ;; current buffer when used as a designator for an operation.
  (or (and (or (el-string-p object) (el-process-p object)) (el-get-process object))
      (and *el-buffer-process* (funcall *el-buffer-process* object))
      (el-error "No process for ~A" (print-elisp object))))

(defun el-open-process (args pipe)
  (unless args (return-from el-open-process nil))
  (when (oddp (length args)) (el-signal "malformed-keyword-arg-list"))
  (flet ((arg (key) (el-plist-get args (el-intern key))))
    (let ((name (arg ":name")) (stop (arg ":stop"))
          (command (unless pipe (arg ":command")))
          (plist (and pipe (arg ":plist")))
          (buffer (el-plist-member args (el-intern ":buffer"))))
      (unless (el-string-p name) (el-error "Expected a string for :name"))
      (setq name (el-string name))
      (when (and stop (not pipe)) (el-wrong-type "null" stop))
      (el-list-length command)
      (when (first command)
        (dolist (item command) (el-process-string item))
        (el-signal "file-error" (list "Asynchronous subprocesses are unavailable" (first command))))
      (el-list-length plist)
      (let ((process (make-el-process
                      :pipe pipe :query (not (arg ":noquery"))
                      :status (el-intern (cond (stop "stop") (pipe "open") (t "run")))
                      :command (if stop t (copy-list command))
                      :filter (or (arg ":filter") (el-intern "internal-default-process-filter"))
                      :sentinel (or (arg ":sentinel") (el-intern "internal-default-process-sentinel"))
                      :plist (copy-list plist)))
            ;; As in Emacs 31, omitting :buffer on a pipe differs from
            ;; explicitly passing nil. An ordinary process defaults to nil.
            (target (if buffer (second buffer) (and pipe *el-attach-process* name))))
        (miricl-threads:without-interrupts
          (cond (*el-attach-process* (funcall *el-attach-process* process target))
                (target (el-error "Process buffers require an editor")))
          (setf (el-process-name process)
                (loop for index from 0
                      for candidate = (if (zerop index) name (format nil "~A<~D>" name index))
                      unless (el-get-process candidate) return candidate))
          (push process *el-processes*))
        process))))

(defun el-notify-process (process message)
  (let ((inhibit (el-intern "inhibit-quit")))
    (progv (list inhibit) (list (el-binding-value inhibit t))
      (handler-case (el-funcall (el-process-sentinel process) process message)
        (elisp-error (condition)
          (when (el-value (el-intern "debug-on-error")) (error condition))
          (el-funcall (el-intern "message") "Error in process sentinel: %S"
                      (el-error-descriptor condition)))))))

(defvar *el-notify-process* #'el-notify-process)

(defun el-delete-process (&optional object)
  (let* ((process (el-resolve-process object)) (pipe (el-process-pipe process)))
    ;; Remove the entry before invoking Lisp. The sentinel can delete
    ;; the same object again, or create a process under its old name.
    (when (miricl-threads:without-interrupts
            (when (member process *el-processes*)
              (setq *el-processes* (delete process *el-processes*))
              (setf (el-process-status process) (el-intern (if pipe "closed" "signal")))))
      (funcall *el-notify-process* process (format nil "~A~%" (if pipe "finished" "killed")))))
  nil)

(el-primitives
 ("processp" (object) el-process-p)
 ("get-process" (name) el-get-process)
 ("delete-process" (&optional process) el-delete-process))
(def-el "make-process" (&rest args) (el-open-process args nil))
(def-el "make-pipe-process" (&rest args) (el-open-process args t))
(def-el "process-list" () (copy-list *el-processes*))
(def-el "process-name" (process) (el-process-name (el-check-process process)))
(def-el "process-buffer" (process) (el-process-buffer (el-check-process process)))
(def-el "process-type" (process)
  (el-intern (if (el-process-pipe (el-resolve-process process)) "pipe" "real")))
(def-el "process-status" (process)
  (let ((p (if (el-string-p process) (el-get-process process) (el-resolve-process process))))
    (and p (el-process-status p))))
(def-el "process-command" (process) (el-process-command (el-check-process process)))
(def-el "process-tty-name" (process &optional stream)
  (declare (ignore stream)) (el-check-process process) nil)
(def-el "set-process-window-size" (process height width)
  (el-check-process process)
  ;; Pipes have no tty. GNU Emacs validates both unsigned short dimensions
  ;; even when the process has no terminal to resize.
  (dolist (n (list height width))
    (unless (integerp n) (el-wrong-type "integerp" n))
    (unless (typep n '(unsigned-byte 16)) (el-signal "args-out-of-range" (list n 0 65535))))
  nil)
(def-el "process-query-on-exit-flag" (process) (el-process-query (el-check-process process)))
(def-el "set-process-query-on-exit-flag" (process flag)
  (setf (el-process-query (el-check-process process)) (not (null flag))) flag)
(def-el "process-filter" (process) (el-process-filter (el-check-process process)))
(def-el "set-process-filter" (process filter)
  (setf (el-process-filter (el-check-process process))
        (or filter (el-intern "internal-default-process-filter"))))
(def-el "process-sentinel" (process) (el-process-sentinel (el-check-process process)))
(def-el "set-process-sentinel" (process sentinel)
  (setf (el-process-sentinel (el-check-process process))
        (or sentinel (el-intern "internal-default-process-sentinel"))))
(def-el "process-plist" (process) (el-process-plist (el-check-process process)))
(def-el "set-process-plist" (process plist)
  (el-check-process process)
  (el-list-length plist)
  (setf (el-process-plist process) plist))

(def-el "internal-default-process-filter" (process text)
  (el-check-process process)
  (unless (el-string-p text) (el-wrong-type "stringp" text))
  (when (el-process-buffer process) (funcall *el-process-output* process text t)))
(def-el "internal-default-process-sentinel" (process message)
  (el-check-process process)
  (unless (el-string-p message) (el-wrong-type "stringp" message))
  (when (and (el-process-buffer process)
             (member (el-process-status process) (list (el-intern "closed") (el-intern "signal"))))
    (funcall *el-process-output* process
             (format nil "~%Process ~A ~A" (el-process-name process) (el-string message)) nil)))
