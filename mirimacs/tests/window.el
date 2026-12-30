;;; Selected view, history and file visits shared with Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-window-check (value name)
  (unless value (error "Window test failed: %s" name)))

(mirimacs-window-check
 (and (eq (frame-first-window) (selected-window))
      (eq (previous-window) (selected-window))
      (eq (next-window nil t) (minibuffer-window))
      (eq (previous-window (minibuffer-window) t) (selected-window)))
 'window-order)

(let ((key (make-symbol "test-terminal-parameter")))
  (mirimacs-window-check
   (and (not (set-terminal-parameter nil key 8))
        (eq 8 (set-terminal-parameter (selected-frame) key 9))
        (eq 9 (cdr (assq key (terminal-parameters))))
        (eq 9 (terminal-parameter (frame-terminal) key))
        (eq 9 (set-terminal-parameter nil key nil)))
   'terminal-parameters))

(mirimacs-window-check
 (and (force-window-update) (force-window-update (selected-window))
      (not (force-window-update 'invalid))
      (with-temp-buffer
        (not (or (force-window-update (current-buffer))
                 (force-window-update (buffer-name))))))
 'force-window-update)

(dolist (device (list nil (selected-frame) (frame-terminal)))
  (mirimacs-window-check (eq (terminal-live-p device) t) 'terminal-live)
  ;; In batch mode Emacs uses a hidden initial frame.
  (mirimacs-window-check
   (eq (tty-top-frame device) (unless (frame-initial-p) (selected-frame)))
   'tty-top-frame))

(mirimacs-window-check
 (and (not (terminal-live-p 'invalid))
      (condition-case err (progn (tty-top-frame 'invalid) nil)
        (wrong-type-argument (equal err '(wrong-type-argument terminal-live-p invalid)))))
 'invalid-terminal)

(mirimacs-window-check
 (and (memq (frame-terminal) (terminal-list))
      (eq (tty-top-frame) (tty-top-frame nil))
      (eq (selected-window) (set-frame-selected-window nil (selected-window) t))
      (equal (terminal-name) (terminal-name (selected-frame)))
      (eq (terminal-coding-system) (terminal-coding-system (frame-terminal)))
      (eq (keyboard-coding-system) (keyboard-coding-system (selected-frame)))
      (eq (last-nonminibuffer-frame) (selected-frame))
      (eq (let ((text-quoting-style 'straight)) (text-quoting-style)) 'straight))
 'text-terminal)

(defvar mirimacs-menu-state nil)
(setq mirimacs-menu-state nil)
(mirimacs-window-check
 (and (frame-or-buffer-changed-p 'mirimacs-menu-state)
      (vectorp mirimacs-menu-state)
      (not (frame-or-buffer-changed-p 'mirimacs-menu-state))
      (with-temp-buffer (not (frame-or-buffer-changed-p 'mirimacs-menu-state))))
 'hidden-buffers)
(let ((test (generate-new-buffer "mirimacs-menu-buffer")))
  (unwind-protect
      (with-current-buffer test
        (mirimacs-window-check
         (and (frame-or-buffer-changed-p 'mirimacs-menu-state)
              (progn (insert "a") (frame-or-buffer-changed-p 'mirimacs-menu-state))
              (progn (setq buffer-read-only t) (frame-or-buffer-changed-p 'mirimacs-menu-state))
              (not (frame-or-buffer-changed-p 'mirimacs-menu-state)))
         'menu-state))
    (kill-buffer test)))
(mirimacs-window-check (frame-or-buffer-changed-p 'mirimacs-menu-state) 'removed-buffer)

(let* ((original (current-buffer))
       (frame (selected-frame))
       (root (selected-window))
       (mini (minibuffer-window frame))
       (first (get-buffer-create "mirimacs-view-1"))
       (second (get-buffer-create "mirimacs-view-2"))
       (file (expand-file-name "mirimacs-window-visit.txt"))
       (other (generate-new-buffer-name "mirimacs-view-3")))
  (unwind-protect
      (progn
        (mirimacs-window-check
         (and (frame-live-p frame) (window-live-p root) (window-valid-p mini)
              (eq root (frame-root-window frame)) (eq root (frame-selected-window frame))
              (eq frame (window-frame root)) (null (window-parent root))
              (window-minibuffer-p mini) (minibufferp (window-buffer mini))
              (not (window-minibuffer-p root)) (not (active-minibuffer-window))
              (equal (window-list) (list root)) (equal (window-list frame t mini) (list mini root))
              (> (window-body-width root) 0) (> (window-body-height root) 0))
         'frame)
        (mirimacs-window-check (eq (switch-to-buffer first) first) 'switch)
        (insert "one\n二\nthree")
        (goto-char 7)
        (set-window-start nil 5 t)
        (with-current-buffer second
          (mirimacs-window-check
           (and (eq (window-buffer) first) (eq (get-buffer-window first) root)
                (not (get-buffer-window)) (= (window-start) 5) (= (window-point) 7))
           'temporary-buffer))
        (mirimacs-window-check (null (set-window-buffer nil second)) 'display)
        (mirimacs-window-check
         (and (eq first (current-buffer)) (eq second (window-buffer))
              (eq root (select-window root)) (eq second (current-buffer)))
         'selection)
        (let ((entry (assq first (window-prev-buffers))))
          (mirimacs-window-check
           (and (= (marker-position (nth 1 entry)) 5)
                (= (marker-position (nth 2 entry)) 7))
           'history))
        (with-current-buffer first
          (goto-char 1)
          (insert "abc\n"))
        (switch-to-buffer first t)
        (mirimacs-window-check
         (and (= (window-start) 9) (= (window-point) 11) (= (point) 11)
              (eq (car (buffer-list)) second))
         'restore)
        (set-window-dedicated-p nil t)
        (mirimacs-window-check
         (condition-case nil (progn (set-window-buffer nil second) nil) (error t))
         'dedication)
        (set-window-dedicated-p nil nil)
        (mirimacs-window-check
         (and (eq (pop-to-buffer-same-window second) second)
              (eq (window-buffer root) second) (eq (selected-window) root)
              (eq (set-window-parameter root 'mirimacs-test 'value) 'value)
              (eq (window-parameter root 'mirimacs-test) 'value))
         'same-window)
        (mirimacs-window-check
         (and (eq (switch-to-prev-buffer) first) (eq (window-buffer) first)
              (eq (switch-to-next-buffer) second) (eq (window-buffer) second))
         'previous-next)
        (let ((visit (find-file-noselect file)))
          (mirimacs-window-check
           (and (eq second (current-buffer)) (eq second (window-buffer))
                (eq visit (get-file-buffer file)) (eq visit (find-file file))
                (eq root (selected-window)) (eq visit (window-buffer))
                (eq visit (current-buffer)))
           'file-visit))
        (switch-to-buffer other)
        (mirimacs-window-check
         (and (equal (buffer-name) other) (eq (window-buffer) (current-buffer)))
         'new-buffer)
        (let ((dead (current-buffer)))
          (kill-buffer dead)
          (mirimacs-window-check
           (and (buffer-live-p (window-buffer)) (eq (window-buffer) (current-buffer))
                (not (assq dead (window-prev-buffers))))
           'kill)))
    (set-window-dedicated-p root nil)
    (set-window-parameter root 'mirimacs-test nil)
    (switch-to-buffer original)
    (kill-buffer first)
    (kill-buffer second)
    (when (get-file-buffer file) (kill-buffer (get-file-buffer file)))
    (when (get-buffer other) (kill-buffer other))))

'window-ok
