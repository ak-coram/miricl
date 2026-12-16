;;; editor-reconnect.el --- Reopen a stock client after page reload -*- lexical-binding: t; -*-
(load-file "editor/miricl-reconnect.el")
(load-file "tests/editor-emacs.el")

(if miricl-slime (slime-setup) (sly-setup))
(add-hook (if miricl-slime 'slime-connected-hook 'sly-connected-hook) #'miricl-ready t)
(miricl-attach)
(if miricl-slime (miricl-follow-slime) (miricl-follow-sly))
(dotimes (index 3)
  (when (> index 0)
    (miricl-wait (lambda () miricl-connected) "the automatic reconnect")
    (setq miricl-connection (if miricl-slime (slime-current-connection) (sly-current-connection)))
    (miricl-wait-for-prompt))
  ;; Connection-info succeeds before the asynchronous contribs create
  ;; a new REPL channel. Check a real submission on each fresh channel.
  (miricl-check-output (miricl-submit "(+ 64 cl-user::*app-count*)") "105")
  (setq miricl-connected nil miricl-connection nil miricl-repl nil)
  (message "miricl handshake %d ready" (1+ index)))
(if miricl-slime (slime-disconnect) (sly-disconnect))
(when miricl--followers (error "Manual disconnect left pending reconnect work"))

;; The last reload requires a secret. A clean client without that secret
;; must stop after the first rejected handshake, even if the listener
;; refused earlier TCP attempts during startup.
(miricl-attach)
(if miricl-slime (miricl-follow-slime) (miricl-follow-sly))
(let ((closed 0))
  (add-hook (if miricl-slime 'slime-net-process-close-hooks 'sly-net-process-close-hooks)
            (lambda (_connection) (cl-incf closed)))
  (setq miricl-connected nil miricl-connection nil miricl-repl nil)
  (message "miricl authentication check ready")
  (miricl-wait (lambda () (or (null miricl--followers) (> closed 2)))
               "a rejected handshake")
  (when (or miricl-connected miricl--followers (/= closed 2))
    (error "Expected a reload and one rejected handshake, saw %d closes" closed)))
(message "Guest editor interaction passed.")
