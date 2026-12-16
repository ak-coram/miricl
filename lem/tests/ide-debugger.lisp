;;; Run the commands in the live editor and inspect the user-visible stop.
(in-package :cl-user)

(defparameter *browser-debug-origin* nil)
(defparameter *browser-debug-source* nil)
(defparameter *browser-debug-id* nil)

(defun browser-debug-session ()
  (lem-lisp-mode/connection:connection-session
   (lem-lisp-mode/connection:current-connection)))

(defun browser-debug-start ()
  (setf *browser-debug-origin* (lem:current-buffer)
        *browser-debug-source* (lem:make-buffer "*browser-debug.lisp*"))
  (lem:switch-to-buffer *browser-debug-source*)
  (lem:change-buffer-mode *browser-debug-source* 'lem-lisp-mode/internal::lisp-mode)
  (lem:insert-string (lem:current-point)
                     "(in-package :cl-user)
                      (defun browser-recover (x)
                        (restart-case (error \"browser pause\")
                          (use-it (v) (+ v x))))
                      (browser-recover 13)")
  (lem-lisp-mode/internal::lisp-debug-region
   (lem:buffer-start-point *browser-debug-source*) (lem:buffer-end-point *browser-debug-source*))
  (setf *browser-debug-id* (miricl-ide-services::session-next-id (browser-debug-session))))

(defun browser-debug-visible-p (&optional reply)
  (let ((buffer (lem:get-buffer "*Lisp Debugger*")))
    (and buffer (eq buffer (lem:window-buffer (lem:current-window))) (lem:buffer-read-only-p buffer)
         (let ((text (lem:buffer-text buffer)))
           (and (search "browser pause" text)
                (search "X = 13" text)
                (search "*browser-debug.lisp*:" text)
                (or (not reply) (search reply text))
                t)))))

(defun browser-debug-at-source-p ()
  (and (eq *browser-debug-source* (lem:window-buffer (lem:current-window)))
       ;; RESTART-CASE expands a direct ERROR into a restart-aware signal.
       ;; Its live frame may be attributed to the whole macro invocation.
       (let ((text (lem:buffer-text *browser-debug-source*))
             (offset (1- (lem:position-at-point (lem:buffer-point *browser-debug-source*)))))
         (or (= offset (search "(restart-case " text))
             (= offset (search "(error " text))))))

(defun browser-debug-restart ()
  (lem:switch-to-window (lem:pop-to-buffer (lem:get-buffer "*Lisp Debugger*")))
  (lem-lisp-mode/internal::lisp-debug-restart 0 "(list 29)"))

(defun browser-debug-resumed-p ()
  (let ((result (miricl-ide-services:result (browser-debug-session) *browser-debug-id*)))
    (and (null (lem:get-buffer "*Lisp Debugger*"))
         (eq :ok (miricl-ide-services:request-state result))
         (equal '(42) (miricl-ide-services:request-values result)))))

(defun browser-debug-finish ()
  (lem-lisp-mode/internal::lisp-toggle-debugger)
  (lem:switch-to-buffer *browser-debug-origin*)
  (lem:delete-buffer *browser-debug-source*))
(values)
