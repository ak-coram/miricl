;;;; The current buffer determines the working directory even when another
;;;; buffer receives the output. Resolve that buffer before starting a child.
(in-package #:miriel)

(defun editor-process-receiver (destination)
  (let ((buffer (cond ((eq destination t) *el-buffer*)
                      ((el-string-p destination) (el-create-buffer destination))
                      ((el-buffer-p destination) (el-live-buffer destination))
                      (t (el-wrong-type "stringp" destination)))))
    (lambda (text)
      (el-with-thread-buffer (buffer)
        (el-insert text)))))

(defun editor-process-region (start end delete)
  ;; Snapshot before running change hooks. A nil START includes any text
  ;; outside the restriction, but only deleting it widens the buffer.
  (prog1 (editor-output-string (if start (el-buffer-value start end) (el-buffer-string)))
    (when delete
      (if start (el-delete-region start end)
          (progn (el-clear-labels) (el-widen) (el-delete-region 1 (el-point-max)))))))

(setq *el-process-receiver* #'editor-process-receiver
      *el-process-region* #'editor-process-region)
