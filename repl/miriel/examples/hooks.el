;;; -*- lexical-binding: t; -*-

(defvar preview-hook nil "Functions to run before showing the title.")

(let* ((title "new arrivals")
       (preview-hook
        (list (lambda () (setq title (upcase title)))
              (lambda () (setq title (concat "Draft: " title))))))
  (run-hooks 'preview-hook)
  title)
