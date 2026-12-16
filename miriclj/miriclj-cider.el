;;; miriclj-cider.el --- Connect CIDER to a running miriclj application -*- lexical-binding: t; -*-

(require 'cider)
(require 'cider-apropos)

(defun miriclj-cider--init ()
  (when (and cider-redirect-server-output-to-repl
             (cider-nrepl-op-supported-p "cider/out-subscribe"))
    (cider--subscribe-repl-to-server-out)))

;;;###autoload
(defun miriclj-cider-connect (port)
  "Connect CIDER to a local miriclj listener on PORT for this project."
  (interactive (list (read-number "miriclj port: " 7888)))
  ;; CIDER's default init form references the JVM clojure.core/require.
  (let* ((cider-repl-init-code nil)
         (repl (cider-nrepl-connect
                (list :host "127.0.0.1" :port port :repl-type 'clj
                      :project-dir default-directory
                      :repl-init-function #'miriclj-cider--init))))
    (process-put (get-buffer-process repl) 'miriclj-project default-directory)
    repl))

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
          (let ((repl (miriclj-cider-connect port)))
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
    (unless (and (process-live-p process) (process-get process 'miriclj-project)
                 (vectorp remote) (= (length remote) 5)
                 (equal (substring remote 0 4) [127 0 0 1]))
      (user-error "Run this in a local REPL opened by miriclj-cider-connect"))
    (unless (assq process miriclj-cider--followers)
      (process-put process 'miriclj-port (aref remote 4))
      (push (cons process nil) miriclj-cider--followers)
      (add-function :after (process-sentinel process) #'miriclj-cider--closed))))

;;;###autoload
(defun miriclj-cider-apropos (query &optional ns docs private case-sensitive)
  "Search miriclj Vars for QUERY.  With a prefix, prompt for search options."
  (interactive (cider-apropos--read-args))
  ;; CIDER gates its regular apropos command on the JVM runtime version.
  ;; Keep its normal query options and browser without changing other REPLs.
  (let* ((result (cider-nrepl-sync-request
                  `("op" "cider/apropos"
                    "query" ,(replace-regexp-in-string "[ \t]+" ".+" query)
                    "exclude-regexps" ,cider-filtered-namespaces-regexps
                    ,@(when ns `("search-ns" ,ns))
                    ,@(when docs '("docs?" "t"))
                    ,@(when private '("privates?" "t"))
                    ,@(when case-sensitive '("case-sensitive?" "t")))))
         (matches (nrepl-dict-get result "apropos-matches")))
    (cond ((member "error" (nrepl-dict-get result "status"))
           (user-error "%s" (or (nrepl-dict-get result "error-msg") (nrepl-dict-get result "message"))))
          (matches (cider-show-apropos (cider-apropos-summary query ns docs private case-sensitive)
                                       matches query docs))
          (t (message "No apropos matches for %S" query)))))

(provide 'miriclj-cider)
;;; miriclj-cider.el ends here
