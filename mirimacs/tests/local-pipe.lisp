;;;; An in-image peer posts bytes, while only the caller's wait can run
;;;; the filter. Exercise this with host subprocesses disabled too.
(in-package #:miriel)
(let ((stream nil) (events nil) (disposals 0)
      (data (miricl-utf8:encode "λ🐦"))
      (*el-process-available* nil))
  (flet ((connect (receive)
           (setq stream receive)
           (lambda (bytes)
             (unless bytes (incf disposals))
             (funcall receive bytes))))
    (let ((pipe (el-local-pipe "mirimacs-local" #'connect)))
      (unwind-protect
           (progn
             (el-funcall (el-intern "set-process-filter") pipe
                         (lambda (process text) (assert (eq process pipe)) (push text events)))
             (el-funcall (el-intern "set-process-sentinel") pipe
                         (lambda (process reason) (declare (ignore reason))
                           (push (el-process-status process) events)))
             (el-stop-process pipe t)
             (el-process-send-string pipe "λ🐦")
             (assert (not (el-accept-process-output pipe 0 nil t)))
             (el-stop-process pipe nil)
             (assert (null events))
             (assert (el-accept-process-output pipe 0 nil t))
             (assert (equal (el-string (pop events)) "λ🐦"))
             ;; jsonrpc.el switches the process to binary during setup.
             (el-funcall (el-intern "set-process-coding-system") pipe (el-intern "binary") (el-intern "binary"))
             (el-process-send-string pipe "λ🐦")
             (funcall stream nil)
             (assert (null events))
             (assert (el-accept-process-output pipe 0 nil t))
             (assert (eq (pop events) (el-intern "closed")))
             (let ((bytes (pop events)))
               (assert (and (el-byte-string-p bytes) (equalp bytes data))))
             (assert (not (el-process-live-p pipe))))
        (el-delete-process pipe)))
    (let ((pipe (el-local-pipe "mirimacs-local" #'connect)))
      (el-delete-process pipe)
      (funcall stream data)
      (el-delete-process pipe)
      (assert (and (= disposals 1) (null events) (not (el-process-live-p pipe)))))))
;; A process filter can queue work for an immediate timer, as jsonrpc.el
;; does for each complete message. An integer JUST-THIS-ONE defers it.
(let* ((*el-process-available* nil)
       (pipe (el-local-pipe "timer-output" #'identity))
       (silent (el-local-pipe "timer-silent" #'identity)))
  (unwind-protect
       (dolist (wait (list nil t 1 silent))
         (let (state)
           (el-funcall (el-intern "set-process-filter") pipe
                       (lambda (process text)
                         (declare (ignore process text))
                         (setq state :read)
                         (el-funcall (el-intern "run-at-time") 0 nil (lambda () (setq state :timer)))))
           (el-process-send-string pipe "x")
           ;; Reading another process runs its filter and timer without
           ;; satisfying a targeted wait for the silent pipe.
           (if (eq wait silent)
               (assert (not (el-accept-process-output silent 0)))
               (assert (el-accept-process-output (and wait pipe) 0 nil wait)))
           (assert (eq state (if (integerp wait) :read :timer)))
           (el-accept-process-output nil 0)
           (assert (eq state :timer))))
    (el-delete-process silent)
    (el-delete-process pipe)))
(in-package #:cl-user)
(values)
