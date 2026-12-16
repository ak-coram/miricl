;;; editor-emacs.el --- Shared helpers for stock SLIME and SLY -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst miricl-slime (featurep 'slime))
(defconst miricl-port (string-to-number (getenv "MIRICL_EDITOR_PORT")))
(defvar miricl-connected nil)
(defvar miricl-connection nil)
(defvar miricl-repl nil)

(defun miricl-ready ()
  (setq miricl-connected t))

(defun miricl-debugger ()
  (car (if miricl-slime (sldb-buffers miricl-connection)
         (sly-db-buffers miricl-connection))))

(defun miricl-wait (predicate description)
  (let ((end (+ (float-time) 40)))
    (while (not (funcall predicate))
      (when (or (> (float-time) end)
                (and miricl-connection (not (process-live-p miricl-connection))))
        (error "Waiting for %s. REPL %S, debugger %S" description
               (when (buffer-live-p miricl-repl)
                 (with-current-buffer miricl-repl
                   (buffer-substring-no-properties (max 1 (- (point-max) 1500)) (point-max))))
               (when-let* ((buffer (miricl-debugger)))
                 (with-current-buffer buffer
                   (buffer-substring-no-properties 1 (min 1400 (point-max)))))))
      (accept-process-output nil 0.02))))

(defun miricl-prompt ()
  (when (buffer-live-p miricl-repl)
    (with-current-buffer miricl-repl
      (if miricl-slime
          (and (markerp slime-repl-prompt-start-mark)
               (marker-position slime-repl-prompt-start-mark))
        ;; The overlay exists before CREATE-MREPL acknowledges its channel.
        (and sly-mrepl--remote-channel
             (overlayp sly-mrepl--last-prompt-overlay)
             (< (overlay-start sly-mrepl--last-prompt-overlay)
                (overlay-end sly-mrepl--last-prompt-overlay))
             (overlay-start sly-mrepl--last-prompt-overlay))))))

(defun miricl-attach ()
  (setq miricl-connected nil miricl-repl nil
        miricl-connection (if miricl-slime (slime-connect "127.0.0.1" miricl-port)
                            (sly-connect "127.0.0.1" miricl-port)))
  (miricl-wait-for-prompt))

(defun miricl-wait-for-prompt ()
  (miricl-wait (lambda () miricl-connected) "the connected hook")
  (miricl-wait
   (lambda ()
     (setq miricl-repl (if miricl-slime (slime-repl-buffer nil miricl-connection)
                         (sly-mrepl--find-buffer miricl-connection)))
     (miricl-prompt))
   "the first REPL prompt")
  (switch-to-buffer miricl-repl)
  (message "Attached %s on port %d" (buffer-name miricl-repl) miricl-port))

(defun miricl-disconnect ()
  (if miricl-slime (slime-disconnect) (sly-disconnect))
  (miricl-wait (lambda () (not (process-live-p miricl-connection))) "disconnect"))

(defun miricl-submit (text)
  (with-current-buffer miricl-repl
    (goto-char (point-max))
    (insert text)
    (prog1 (point)
      (if miricl-slime (slime-repl-return) (sly-mrepl-return)))))

(defun miricl-output (start)
  (with-current-buffer miricl-repl (buffer-substring-no-properties start (point-max))))

(defun miricl-check-output (start &rest expected)
  (miricl-wait (lambda () (> (or (miricl-prompt) 0) start)) "the next REPL prompt")
  (let ((output (miricl-output start)))
    (dolist (part expected)
      (unless (string-match-p (regexp-quote part) output)
        (error "Expected %S in REPL output %S" part output)))))
