;;;; Exercises the server in the terminal's (or page's) live Lisp image.
(in-package #:cl-user)

;; Keep only the baseline names, including duplicates. A native thread
;; object in the test fixture would by itself prevent an inactive save.
(defun editor-thread-names ()
  (sort (mapcar #'miricl-threads:thread-name (miricl-threads:all-threads)) #'string<))
(defvar *editor-main-threads* (editor-thread-names))
(defvar *editor-clients* (make-hash-table))
(defvar *editor-lock* (miricl-threads:make-lock))
(defvar *app-count* 41)
(defvar *editor-cleaned* nil)

(defun editor-stop-in-debugger (server)
  (unwind-protect (error "Editor disconnect at a live stop")
    (pushnew server *editor-cleaned*)))

(defun editor-exited (server)
  (loop repeat 250
        when (member server *editor-cleaned*) return :editor-cleaned
        do (sleep 1/100)
        finally (error "Suspended request did not unwind.")))

(defun editor-arrive (server paired)
  ;; Don't allow the first client to disconnect before the other REPL
  ;; has actually executed code in the same live image.
  (miricl-threads:with-lock-held (*editor-lock*)
    (setf (gethash server *editor-clients*) (incf *app-count*)))
  (when paired
    (loop repeat 1000
          until (gethash (ecase server (:swank :slynk) (:slynk :swank)) *editor-clients*)
          do (sleep 1/100)
          finally (assert (= 2 (hash-table-count *editor-clients*)))))
  :editor-attached)

(defun editor-start (server port &optional (persistent t))
  (assert (= port (funcall (find-symbol "CREATE-SERVER" server)
                           :port port :style :spawn :dont-close persistent)))
  :editor-listening)

(defun editor-stop (server port)
  (funcall (find-symbol "STOP-SERVER" server) port)
  :editor-stopped)

(defun editor-cancel-new-worker (server)
  (let ((backend (ecase server (:swank :swank/backend) (:slynk :slynk-backend)))
        (entered nil)
        worker)
    ;; Queue cancellation before the worker can install its unwind cleanup.
    (miricl-threads:without-interrupts
      (setf worker (funcall (find-symbol "SPAWN" backend) (lambda () (setf entered t))))
      (funcall (find-symbol "REGISTER-THREAD" backend) 'cancel-test worker)
      (funcall (find-symbol "KILL-THREAD" backend) worker))
    (assert (handler-case
                (progn (miricl-threads:join-thread
                        (funcall (find-symbol "EDITOR-THREAD-NATIVE" backend) worker))
                       nil)
              (miricl-threads:abnormal-exit () t)))
    (assert (not entered))
    :editor-cancelled))

(defun editor-authentication (server enabled)
  (setf (symbol-value (find-symbol "*CONNECTION-SECRET*" server))
        (and enabled "editor fixture λ"))
  :editor-configured)

(defun editor-idle ()
  (loop repeat 500
        for current = (editor-thread-names)
        when (equal current *editor-main-threads*) return :editor-idle
        do (sleep 1/100)
        finally (error "Expected initial threads ~S, found ~S." *editor-main-threads* current)))
