;;; Major mode reset in GNU Emacs 31.1 and mirimacs.  -*- lexical-binding: t; -*-

(defvar mirimacs-reset-variable 'default)

(with-temp-buffer
  (buffer-enable-undo)
  (insert "one")
  (let ((undo buffer-undo-list)
        (abbrevs (default-value 'local-abbrev-table))
        (width (default-value 'tab-width))
        (map (make-sparse-keymap))
        (syntax (make-syntax-table))
        (permanent (make-symbol "permanent"))
        seen)
    (setq major-mode 'old-mode mode-name "Old" buffer-invisibility-spec nil
          buffer-file-name "/example/file" default-directory "/example/"
          buffer-file-coding-system 'utf-8-dos buffer-read-only t
          truncate-lines t local-abbrev-table '(old) tab-width 3)
    (use-local-map map)
    (set-syntax-table syntax)
    (set-case-table (copy-sequence (standard-case-table)))
    (unless (and (local-variable-p 'local-abbrev-table)
                 (not (eq (current-case-table) (standard-case-table)))
                 (with-temp-buffer
                   (and (eq local-abbrev-table abbrevs) (= tab-width width))))
      (error "Mode state was shared with another buffer"))
    (put permanent 'permanent-local t)
    (set (make-local-variable permanent) 'saved)
    (setq-local change-major-mode-hook
                (list (lambda ()
                        (setq seen (list major-mode (current-local-map) (syntax-table)))
                        (setq-local mirimacs-reset-variable 'from-hook))))
    (unless (and (null (kill-all-local-variables))
                 (equal seen (list 'old-mode map syntax))
                 (not (local-variable-p 'change-major-mode-hook))
                 (eq mirimacs-reset-variable 'default)
                 (eq major-mode 'fundamental-mode) (equal mode-name "Fundamental")
                 (eq buffer-invisibility-spec t) (null (current-local-map))
                 (eq (syntax-table) (standard-syntax-table))
                 (eq (current-case-table) (standard-case-table))
                 (eq local-abbrev-table abbrevs) (= tab-width width)
                 (eq (symbol-value permanent) 'saved)
                 (eq buffer-file-coding-system 'utf-8-dos) truncate-lines)
      (error "Failed to reset mode or preserve permanent locals"))
    (kill-all-local-variables t)
    (unless (and (not (local-variable-p permanent))
                 (not (local-variable-p 'buffer-file-coding-system))
                 (not (local-variable-p 'truncate-lines))
                 (equal default-directory "/example/")
                 (equal buffer-file-name "/example/file")
                 buffer-read-only (eq undo buffer-undo-list)
                 (equal (buffer-string) "one") (= (point) 4))
      (error "Forced reset lost buffer state or retained a permanent local"))))

(with-temp-buffer
  (let ((hook (make-symbol "mode-hook")) (keep (make-symbol "keep")) seen)
    (put keep 'permanent-local-hook t)
    (fset keep (lambda () (push 'local seen)))
    (set hook (list (lambda () (push 'default seen))))
    (add-hook hook keep nil t)
    (add-hook hook (lambda () (error "Old hook survived")) nil t)
    (kill-all-local-variables)
    (run-hooks hook)
    (unless (equal seen '(default local)) (error "Partial hook reset failed"))
    (kill-all-local-variables t)
    (when (local-variable-p hook) (error "Permanent hook survived forced reset"))))

(with-temp-buffer
  (setq-local mirimacs-reset-variable 'old)
  (setq-local change-major-mode-hook (list (lambda () (error "Stop"))))
  (unless (and (condition-case nil (progn (kill-all-local-variables) nil) (error t))
               (eq mirimacs-reset-variable 'old))
    (error "Reset continued after a failed hook"))
  (kill-local-variable 'change-major-mode-hook)
  (let* (seen
         (watch (lambda (sym value op where)
                  (setq seen (list (symbol-value sym) value op where)))))
    (unwind-protect
        (progn
          (add-variable-watcher 'mirimacs-reset-variable watch)
          (kill-all-local-variables)
          (unless (equal seen (list 'old nil 'makunbound (current-buffer)))
            (error "Watcher missed the old local binding")))
      (remove-variable-watcher 'mirimacs-reset-variable watch)))
  (setq-local mirimacs-reset-variable 'again)
  (let ((mirimacs-reset-variable 'temporary))
    (kill-all-local-variables)
    (unless (eq mirimacs-reset-variable 'default)
      (error "Dynamic binding outlived its local variable")))
  (when (local-variable-p 'mirimacs-reset-variable)
    (error "Unwind restored a killed local")))

'local-variables-ok
