;;; A disabled service must fail before attempting to execute even a local command.
(let ((message (condition-case failure (call-process "git" nil nil nil "--version")
                 (file-error (cadr failure)))))
  (unless (equal message (condition-case failure
                             (call-process-region "preserved" nil "git" nil nil nil "--version")
                           (file-error (cadr failure))))
    (error "Expected the same disabled service for call-process-region"))
  message)
