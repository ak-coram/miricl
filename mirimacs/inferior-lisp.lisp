;;;; An inferior Lisp reads the ordinary character stream sent by Comint.
;;;; Each REPL has private dynamic bindings and shares the editor's definitions.
(in-package #:miriel)

(defun editor-lisp-repl (input output prompt abort)
  (let* ((*package* (find-package :cl-user)) (*readtable* (copy-readtable nil))
         (*standard-input* input) (*standard-output* output)
         (*terminal-io* (make-two-way-stream input output))
         (*query-io* *terminal-io*) (*debug-io* *terminal-io*)
         (*error-output* output) (*trace-output* output)
         (*print-circle* t) (miricl-compiler:*compile-evaluations* t)
         (- nil) (+ nil) (++ nil) (+++ nil) (* nil) (** nil) (*** nil)
         (/ nil) (// nil) (/// nil) (end (gensym)))
    (loop
      (unless (package-name *package*) (setq *package* (find-package :cl-user)))
      (finish-output output)
      (funcall prompt (format nil "~A> " (if (eq *package* (find-package :cl-user))
                                             "CL-USER" (package-name *package*))))
      (when (eq :interrupt
                (catch abort
                  (miricl-threads:with-interrupts
                    (handler-case
                        (let ((form (read input nil end)))
                          (when (eq form end) (return))
                          (setf - form)
                          (let ((values (multiple-value-list (eval form))))
                            (shiftf +++ ++ + form)
                            (shiftf *** ** * (first values))
                            (shiftf /// // / values)
                            (fresh-line output)
                            (dolist (value values) (prin1 value output) (terpri output))))
                      (error (condition)
                        (format output "~&; ~A~%" condition))))
                  nil))
        (clear-input input)
        (format output "~&; Interrupted~%")))))

(defun editor-connect-lisp (receive)
  ;; A region and its terminating newline can arrive in separate writes.
  ;; Use the bundled Gray streams so READ can suspend inside an expression
  ;; without re-reading it or repeating any reader side effects.
  (let ((ready (miricl-threads:make-semaphore)) head tail worker output
        (abort (gensym)) active)
    (labels ((write-output (text)
               (funcall receive (miricl-utf8:encode text)))
             (read-input ()
               (finish-output output)
               (miricl-threads:wait-on-semaphore ready)
               (miricl-threads:without-interrupts
                 (prog1 (pop head) (unless head (setq tail nil)))))
             (run ()
               ;; Deliver an interrupt only inside the REPL's catch.
               (miricl-threads:without-interrupts
                 (unwind-protect
                      (let ((input (swank/backend:make-input-stream #'read-input)))
                        (setq output (swank/backend:make-output-stream #'write-output)
                              active t)
                        (editor-lisp-repl input output #'write-output abort))
                   (setq active nil)
                   (funcall receive nil))))
             (send (bytes)
               (cond ((null bytes)
                      (when (miricl-threads:thread-alive-p worker)
                        (miricl-threads:destroy-thread worker))
                      (funcall receive nil))
                     ((plusp (length bytes))
                      (let ((cell (list (miricl-utf8:decode bytes))))
                        (miricl-threads:without-interrupts
                          (if tail (setf (cdr tail) cell) (setq head cell))
                          (setq tail cell)
                          (miricl-threads:signal-semaphore ready))))))
             (interrupt ()
               (when active
                 (miricl-threads:interrupt-thread worker (lambda () (throw abort :interrupt))))))
      (setq worker (miricl-threads:make-thread #'run :name "Inferior miricl"))
      (values #'send #'interrupt))))

(def-el "mirimacs--inferior-lisp-process" ()
  "Open an inferior Common Lisp process in this editor's VM."
  (el-local-pipe "miricl-repl" #'editor-connect-lisp))
