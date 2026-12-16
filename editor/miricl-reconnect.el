;;; miricl-reconnect.el --- Optional browser reload support -*- lexical-binding: t; -*-

;; Enable on an already connected SLIME or SLY REPL.  A lost connection
;; discards the old client state.  Only connection refusal is retried.
;; A successful TCP connection gets exactly one protocol handshake.

(require 'cl-lib)
(declare-function sly-connect "sly")
(declare-function slime-connect "slime")
(declare-function sly-current-connection "sly")
(declare-function slime-current-connection "slime")

(cl-defstruct miricl-follow client process port timer ready)
(defvar miricl--followers nil)

(defun miricl--forget (state)
  (when (timerp (miricl-follow-timer state))
    (cancel-timer (miricl-follow-timer state)))
  (setf (miricl-follow-timer state) nil)
  (setq miricl--followers (delq state miricl--followers)))

(defun miricl-cancel-reconnect ()
  "Stop watching connections and cancel outstanding miricl retries."
  (interactive)
  (mapc #'miricl--forget (copy-sequence miricl--followers)))

(defun miricl--ready (connection)
  (when-let* ((state (cl-find connection miricl--followers :key #'miricl-follow-process)))
    (setf (miricl-follow-ready state) t)))

(defun miricl--schedule (state remaining)
  (if (zerop remaining)
      (miricl--forget state)
    (setf (miricl-follow-timer state)
          (run-at-time 0.5 nil #'miricl--retry state (1- remaining)))))

(defun miricl--retry (state remaining)
  (when (memq state miricl--followers)
    (setf (miricl-follow-timer state) nil)
    (condition-case err
        (setf (miricl-follow-process state)
              (if (eq 'sly (miricl-follow-client state))
                  (sly-connect "127.0.0.1" (miricl-follow-port state))
                (slime-connect "127.0.0.1" (miricl-follow-port state))))
      (file-error (miricl--schedule state remaining))
      (error (miricl--forget state)
             (message "miricl connection failed: %s" (error-message-string err))))))

(defun miricl--closed (connection)
  (when-let* ((state (cl-find connection miricl--followers :key #'miricl-follow-process)))
    ;; Manual disconnect runs the hook while the stream is still live.
    ;; SLY also records an explicit close reason.  Authentication and
    ;; version failures happen before the client's connected hook.
    (if (and (miricl-follow-ready state)
             (not (process-live-p connection))
             (or (eq (miricl-follow-client state) 'slime)
                 (string-prefix-p "Lisp connection closed unexpectedly:"
                                  (or (process-get connection 'sly-net-close-reason) ""))))
        (progn
          (setf (miricl-follow-ready state) nil (miricl-follow-process state) nil)
          (miricl--schedule state 30))
      (miricl--forget state))))

(defun miricl--watch (client connection)
  (let ((remote (and connection (process-contact connection :remote))))
    (unless (and (process-live-p connection) (vectorp remote) (= (length remote) 5)
                 (equal (substring remote 0 4) [127 0 0 1]))
      (user-error "Select a connected miricl REPL on 127.0.0.1"))
    (unless (cl-find connection miricl--followers :key #'miricl-follow-process)
      (push (make-miricl-follow :client client :process connection
                                :port (aref remote 4) :ready t)
            miricl--followers))))

(defun miricl--slime-ready () (miricl--ready (slime-current-connection)))
(defun miricl--sly-ready () (miricl--ready (sly-current-connection)))

(defun miricl-follow-slime ()
  "Reconnect the current SLIME REPL after a browser reload."
  (interactive)
  (miricl--watch 'slime (slime-current-connection))
  (add-hook 'slime-connected-hook #'miricl--slime-ready)
  (add-hook 'slime-net-process-close-hooks #'miricl--closed))

(defun miricl-follow-sly ()
  "Reconnect the current SLY REPL after a browser reload."
  (interactive)
  (miricl--watch 'sly (sly-current-connection))
  (add-hook 'sly-connected-hook #'miricl--sly-ready)
  (add-hook 'sly-net-process-close-hooks #'miricl--closed))

(provide 'miricl-reconnect)
;;; miricl-reconnect.el ends here
