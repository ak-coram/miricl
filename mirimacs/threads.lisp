;;;; Bind the editor's per-thread state around miriel's green thread entry.
(in-package #:miriel)

(defun el-editor-thread-runner (function)
  (let* ((*el-buffer* (el-thread-context *el-thread*))
         (*el-locals* (el-buffer-locals *el-buffer*))
         (*el-match-data* nil) (*el-match-buffer* nil))
    (el-thread-invoke function)))
(setq *el-thread-runner* #'el-editor-thread-runner)

(defun el-thread-reselect-buffer ()
  (el-set-buffer (el-thread-context *el-thread*)))

(defun el-threads-before-kill (buffer)
  ;; Preflight the whole group before killing the first indirect buffer.
  (miricl-threads:without-interrupts
    (flet ((affected (b) (or (eq b buffer) (eq (el-buffer-base b) buffer))))
      (let ((others (loop for child in *el-children*
                          when (and (not (eq child *el-thread*)) (affected (el-thread-context child)))
                            collect child)))
        ;; The main thread has no persistent native stack to interrupt.
        (unless (or (and (not (eq *el-thread* *el-main-thread*))
                         (affected (el-thread-context *el-main-thread*)))
                    (find t others :key #'el-thread-disposition))
          (when others
            (let ((new (or (find-if-not #'affected *el-buffers*)
                           (el-create-buffer (el-unique-buffer-name "*scratch*")))))
              (dolist (thread others)
                (setf (el-thread-context thread) new)
                (el-thread-interrupt thread
                  (unless (eq (el-thread-disposition thread) (el-intern "silently"))
                    (list (el-intern "thread-buffer-killed")))
                  #'el-thread-reselect-buffer))))
          t)))))
