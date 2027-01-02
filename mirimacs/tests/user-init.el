;;; Record the files and hooks that run in the test home.  -*- lexical-binding: t; -*-

(defun mirimacs-test-init-event (event)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region (concat event "\n") nil (expand-file-name "~/startup.log") t 'nomessage)))

(mirimacs-test-init-event (file-relative-name load-file-name "~/"))
(if (equal (file-name-nondirectory load-file-name) "early-init.el")
    (add-hook 'before-init-hook (lambda () (mirimacs-test-init-event "before")))
  (unless (equal user-init-file load-file-name)
    (mirimacs-test-init-event (format "wrong user-init-file %S" user-init-file)))
  (set-quit-char ?\C-k)
  (scroll-bar-mode -1)
  (add-to-list 'default-frame-alist '(font . "16px monospace"))
  (mirimacs-test-init-event (file-relative-name package-user-dir "~/"))
  (add-hook 'after-init-hook (lambda () (mirimacs-test-init-event "after"))))

(defun mirimacs-test-choices ()
  (interactive)
  (let ((minibuffer-setup-hook
         (list
          (lambda ()
            (let ((prefix (make-overlay (point-min) (point-min)))
                  (menu (make-overlay (point-max) (point-max)))
                  (other (make-overlay (point-max) (point-max))))
              (overlay-put prefix 'before-string "[2] ")
              (overlay-put menu 'before-string
                           (concat (propertize " " 'cursor t) "\n"
                                   (propertize "One" 'face 'highlight) "\nTwo\n"))
              (overlay-put other 'window (minibuffer-selected-window))
              (overlay-put other 'after-string "hidden")
              (window-resize (minibuffer-window) 2)
              (redisplay))))))
    (message "Read %s" (read-string "Choose: " "One"))))
