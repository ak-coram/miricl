;;;; Buffer associations for miriel's subprocesses, sockets and pipes.
(in-package #:miriel)

;; The distribution does not ship a hexl executable. The nil program of
;; start-process requests a connection without running an external tool.
(el-defvar (el-intern "hexl-program-name") nil)

(defun editor-attach-process (process target)
  (let* ((buffer (when target
                   (if (el-string-p target) (el-create-buffer target)
                       (el-live-buffer target))))
         (mark (or (el-process-mark process) (make-el-marker))))
    (when (and buffer (not (eq buffer (el-process-buffer process)))
               (not (eq buffer (el-marker-buffer mark))))
      (el-set-marker mark (1+ (el-text-size (el-buffer-text buffer))) buffer))
    (setf (el-process-mark process) mark (el-process-buffer process) buffer)))

(defun editor-buffer-process (target)
  (let ((buffer (if target (el-get-buffer target) *el-buffer*)))
    (when buffer (find buffer *el-processes* :key #'el-process-buffer))))

(defun editor-delete-buffer-processes (buffer)
  (dolist (process (copy-list *el-processes*))
    (when (eq buffer (el-process-buffer process)) (el-delete-process process))))

(defun editor-process-insert (process text before-markers)
  (let ((buffer (el-process-buffer process))
        (mark (el-process-mark process)) (inhibit (el-intern "inhibit-read-only")))
    (when (el-buffer-name buffer)
      (el-with-thread-buffer (buffer)
        (let ((saved (el-copy-marker (el-point) t)))
          (unwind-protect
               (progv (list inhibit) (list (el-binding-value inhibit t))
                 (el-goto (or (el-marker-position mark) (el-point-max)))
                 (el-insert text before-markers)
                 (el-set-marker mark (el-point)))
            (when (el-marker-buffer saved)
              (el-goto saved)
              (el-set-marker saved nil)))))))
  nil)

(defun editor-notify-process (process message &optional filterp)
  (el-with-thread-buffer (*el-buffer*) (el-notify-process process message filterp)))

(setq *el-attach-process* #'editor-attach-process
      *el-detach-process* (lambda (process) (el-set-marker (el-process-mark process) nil))
      *el-buffer-process* #'editor-buffer-process
      *el-process-output* #'editor-process-insert
      *el-notify-process* #'editor-notify-process)

(def-el "get-buffer-process" (buffer) (when buffer (editor-buffer-process buffer)))
(def-el "set-process-buffer" (process buffer)
  (el-check-process process)
  (when buffer (el-check-buffer buffer))
  (prog1 (editor-attach-process process buffer)
    (when (or (el-process-pipe process) (el-process-network-p process))
      (el-process-contact-put process ":buffer" buffer))))
(def-el "process-mark" (process) (el-process-mark (el-check-process process)))
