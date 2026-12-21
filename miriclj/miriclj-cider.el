;;; miriclj-cider.el --- Optional CIDER reconnect on browser reload -*- lexical-binding: t; -*-

(require 'cider)

(defvar miriclj-cider--followers nil
  "Pairs of watched processes and their pending retry timers.")

;;;###autoload
(defun miriclj-cider-cancel-reconnect ()
  "Stop following miriclj REPLs, including pending retries."
  (interactive)
  (dolist (entry miriclj-cider--followers)
    (if (timerp (cdr entry))
        (cancel-timer (cdr entry))
      (remove-function (process-sentinel (car entry)) #'miriclj-cider--closed)))
  (setq miriclj-cider--followers nil))

(defun miriclj-cider--retry (entry port remaining)
  (when (memq entry miriclj-cider--followers)
    (let ((default-directory (process-get (car entry) 'miriclj-project))
          ;; Never prompt for or inherit a dead REPL's namespace cache.
          (cider-reuse-dead-repls nil))
      (condition-case err
          (let ((repl (cider-connect-clj
                       (list :host "127.0.0.1" :port port :project-dir default-directory))))
            (when (memq entry miriclj-cider--followers)
              (setq miriclj-cider--followers (delq entry miriclj-cider--followers))
              (with-current-buffer repl (miriclj-cider-follow))))
        (error
         ;; CIDER wraps open-network-stream failures in an ordinary error.
         ;; A successful TCP connection gets just one nREPL handshake.
         (if (and (> remaining 1)
                  (equal (error-message-string err)
                         (format "[nREPL] Direct connection to 127.0.0.1:%d failed" port)))
             (setcdr entry (run-at-time 0.5 nil #'miriclj-cider--retry
                                        entry port (1- remaining)))
           (setq miriclj-cider--followers (delq entry miriclj-cider--followers))
           (message "miriclj reconnect stopped: %s" (error-message-string err))))))))

(defun miriclj-cider--closed (process event)
  ;; Let CIDER retire its sessions first. Like nrepl-client-sentinel,
  ;; distinguish explicit deletion from unexpected transport loss.
  (when-let* ((entry (assq process miriclj-cider--followers))
              ((eq (process-status process) 'closed))
              ((null (cdr entry))))
    (if (string-match-p "deleted" event)
        (setq miriclj-cider--followers (delq entry miriclj-cider--followers))
      (setcdr entry (run-at-time 0.5 nil #'miriclj-cider--retry
                                 entry (process-get process 'miriclj-port) 30)))))

;;;###autoload
(defun miriclj-cider-follow ()
  "Reconnect this local miriclj CIDER REPL after a browser reload."
  (interactive)
  (let* ((process (get-buffer-process (current-buffer)))
         (remote (and process (process-contact process :remote))))
    (unless (and (derived-mode-p 'cider-repl-mode) (eq cider-repl-type 'clj)
                 (process-live-p process)
                 (vectorp remote) (= (length remote) 5)
                 (equal (substring remote 0 4) [127 0 0 1]))
      (user-error "Run this in a local CIDER Clojure REPL"))
    (unless (assq process miriclj-cider--followers)
      (process-put process 'miriclj-project (or nrepl-project-dir default-directory))
      (process-put process 'miriclj-port (aref remote 4))
      (push (cons process nil) miriclj-cider--followers)
      (add-function :after (process-sentinel process) #'miriclj-cider--closed))))

(provide 'miriclj-cider)
;;; miriclj-cider.el ends here
