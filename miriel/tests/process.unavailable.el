;;; A disabled service must fail before attempting to execute even a local command.
(unless (and (null (group-name (group-gid))) (null (group-name 0)))
  (error "A detached session inherited host group names"))
(unless (and (null (network-interface-list)) (null (network-interface-list t 'ipv4)))
  (error "A detached session inherited host interfaces"))
(let ((message (condition-case failure (call-process "git" nil nil nil "--version")
                 (file-error (cadr failure)))))
  (unless (equal message (condition-case failure
                             (call-process-region "preserved" nil "git" nil nil nil "--version")
                           (file-error (cadr failure))))
    (error "Expected the same disabled service for call-process-region"))
  (unless (and (equal message (condition-case failure
                                  (start-process "disabled" nil "git" "--version")
                                (file-error (cadr failure))))
               (null (get-process "disabled")))
    (error "Disabled service accepted a child process"))
  message)
