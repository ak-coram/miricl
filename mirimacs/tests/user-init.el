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
  (mirimacs-test-init-event (file-relative-name package-user-dir "~/"))
  (add-hook 'after-init-hook (lambda () (mirimacs-test-init-event "after"))))
