;;; Selected view, history and file visits shared with Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-window-check (value name)
  (unless value (error "Window test failed: %s" name)))

(mirimacs-window-check
 (and (eq (frame-first-window) (selected-window))
      (zerop (window-hscroll))
      (condition-case nil (window-hscroll t) (wrong-type-argument t))
      (zerop (set-window-hscroll (selected-window) -1))
      (zerop (window-hscroll))
      (eq (previous-window) (selected-window))
      (eq (next-window nil t) (minibuffer-window))
      (eq (previous-window (minibuffer-window) t) (selected-window)))
 'window-order)

;; Lisp callers use GNU's movement functions, even when interactive
;; keyboard commands have separate bindings for the text display.
(save-window-excursion
  (with-temp-buffer
    (set-window-buffer nil (current-buffer))
    (insert "one\ntwo\nthree")
    (goto-char 1)
    (let ((noninteractive nil) (goal-column nil) (temporary-goal-column nil)
          (line-move-visual t) (truncate-lines t))
      (mirimacs-window-check
       (and (not (long-line-optimizations-p))
            (not (display--line-is-continued-p))
            (progn (line-move 1 t) (= (point) 5)))
       'visual-line-move)
      (let ((truncate-lines nil) (auto-window-vscroll t) (scroll-conservatively 0)
            (defining-kbd-macro nil) (executing-kbd-macro nil))
        (next-line 1 t)
        (mirimacs-window-check (= (point) 9) 'automatic-vscroll))
      (let ((visual-order-cursor-movement t))
        (right-char 1)
        (mirimacs-window-check
         (and (= (point) 10) (= (move-point-visually 0) 9)
              (condition-case err (move-point-visually nil)
                (wrong-type-argument (eq (cadr err) 'fixnump)))
              (progn (goto-char (point-max))
                     (condition-case nil (move-point-visually 1) (end-of-buffer t))))
         'visual-character)))
    (let ((noninteractive t))
      (mirimacs-window-check
       (and (not (window-line-height)) (not (window-largest-empty-rectangle))
            (condition-case nil (window-line-height nil t) (wrong-type-argument t))
            (condition-case nil (window-lines-pixel-dimensions t) (wrong-type-argument t)))
       'batch-lines))))

(save-window-excursion
  (let ((main (selected-window)) (other-window-scroll-buffer nil)
        (other-window-scroll-default nil))
    (mirimacs-window-check
     (condition-case nil (progn (other-window-for-scrolling) nil) (error t))
     'no-other-window)
    (with-temp-buffer
      (insert "first\nsecond\nthird")
      (goto-char 1)
      (let* ((other-window-scroll-buffer (current-buffer))
             (other-window-scroll-default #'ignore)
             (side (other-window-for-scrolling)))
        (mirimacs-window-check
         (and (eq (window-buffer side) (current-buffer)) (not (eq side main))
              (eq side (other-window-for-scrolling)))
         'pop-up-scroll-buffer)
        (let ((other-window-scroll-buffer nil))
          (mirimacs-window-check
           (and (condition-case nil (other-window-for-scrolling) (wrong-type-argument t))
                (let ((other-window-scroll-default (lambda () side)))
                  (eq side (other-window-for-scrolling))))
           'scroll-default))
        (select-window main)
        (let ((time (window-use-time main)))
          (mirimacs-window-check
           (and (not (window-bump-use-time)) (= time (window-bump-use-time side))
                (< (window-use-time side) (window-use-time main))
                (with-selected-window side (not (window-bump-use-time main))))
           'bump-window))
        (scroll-other-window 1)
        (mirimacs-window-check
         (and (eq (selected-window) main) (= (window-start side) 7))
         'scroll-other)))))

(let* ((win (selected-window)) (prior (window-buffer win))
       (text (generate-new-buffer "mirimacs-text-size")))
  (unwind-protect
      (with-current-buffer text
        (setq-local truncate-lines t)
        (insert "a\tB\n界x\nshort")
        (goto-char 2)
        (mirimacs-window-check
         (and (equal (buffer-text-pixel-size) '(9 . 3))
              (equal (buffer-text-pixel-size (buffer-name) win 6 1) '(6 . 1))
              (eq (window-buffer win) prior)
              (= (point) 2))
         'measure-hidden-buffer)
        (set-window-buffer win text)
        (let ((mode-line-format "example"))
          (mirimacs-window-check
           (and (= (line-pixel-height) 1)
                (equal (window-text-pixel-size) '(9 . 3))
                (equal (window-text-pixel-size win 2 4) '(8 . 1))
                (equal (window-text-pixel-size win 5 (copy-marker 7)) '(3 . 1))
                (equal (window-text-pixel-size win nil nil 5 1 t) '(5 . 2))
                (equal (window-text-pixel-size win nil nil nil nil nil t) '(9 . 2))
                (equal (window-text-pixel-size win '(2 . 1)) '(5 2 5))
                (equal (window-text-pixel-size win '(6 . -1) 3) '(9 2 1))
                (condition-case nil (window-text-pixel-size win '(1 . bad)) (wrong-type-argument t))
                (condition-case nil (buffer-text-pixel-size nil t) (wrong-type-argument t))
                (= (point) 2))
           'measure-window))
        (save-restriction
          (narrow-to-region 5 8)
          (mirimacs-window-check
           (and (equal (window-text-pixel-size win 1 100) '(3 . 1))
                (equal (buffer-text-pixel-size text nil t) '(3 . 1)))
           'measure-narrow))
        (erase-buffer)
        (insert "\n\n  ab   \n\n")
        (mirimacs-window-check
         (and (equal (window-text-pixel-size win t t) '(7 . 2))
              (equal (window-text-pixel-size win nil nil nil 0) '(0 . 0)))
         'measure-trim))
    (set-window-buffer win prior)
    (kill-buffer text)))
(require 'subr-x)
(mirimacs-window-check
 (and (= (string-pixel-width "abc\n12345") 5)
      (equal (truncate-string-pixelwise "abcdef" 4 nil ".") "abc."))
 'measure-string)

(let* ((root (selected-window)) (frame (selected-frame))
       (mini (minibuffer-window)) (right (split-window-right))
       (top (window-pixel-top root)) (edge (window-pixel-left right))
       (bottom (+ top (window-body-height root))))
  (unwind-protect
      (progn
        (set-window-margins root 2 3)
        (mirimacs-window-check
         (and (eq (window-at 0 top) root)
              (eq (window-at edge top frame) right)
              (eq (window-at 0 (window-pixel-top mini)) mini)
              (not (window-at (frame-width) top))
              (not (window-at -1 top))
              (= (window-text-width root) (- (window-total-width root) 5)
                 (1+ (window-body-width root)))
              (= (window-text-width right t) (window-body-width right))
              (= (window-text-height root) (window-body-height root))
              (= (window-text-height mini t) 1)
              (eq (coordinates-in-window-p (cons 0 top) root) 'left-margin)
              (equal (coordinates-in-window-p (cons 2.8 top) root) '(0 . 0))
              (eq (coordinates-in-window-p (cons (- edge 2) top) root) 'right-margin)
              (eq (coordinates-in-window-p (cons (1- edge) top) root) 'vertical-line)
              (eq (posn-area (posn-at-x-y (1- edge) top frame)) 'vertical-line)
              (eq (coordinates-in-window-p (cons (1- edge) bottom) root) 'mode-line)
              (not (coordinates-in-window-p (cons edge top) root))
              (condition-case nil (window-at 1.5 top) (wrong-type-argument t))
              (condition-case nil (coordinates-in-window-p '(0 0) root) (wrong-type-argument t))
              (equal (coordinates-in-window-p (cons edge top) right) '(0 . 0)))
         'window-coordinates))
    (set-window-margins root nil nil)
    (delete-window right)))

(defvar mirimacs-menu-test nil)
(defvar mirimacs-menu-untrusted nil)
(let* ((win (selected-window))
       (buffer (generate-new-buffer "mirimacs-display"))
       (prior (window-buffer win))
       (mirimacs-menu-test "%b")
       (mirimacs-menu-untrusted '((:eval "evaluated") (:propertize "unsafe" face bold))))
  (unwind-protect
      (with-current-buffer buffer
        (unless (and (local-variable-p 'buffer-display-time)
                     (local-variable-p 'buffer-display-count)
                     (not buffer-display-time)
                     (zerop buffer-display-count))
          (error "New buffer was already displayed"))
        (insert "one\ntwo")
        (set-window-buffer win buffer)
        (set-window-buffer win buffer)
        (unless (and (= buffer-display-count 2) buffer-display-time
                     (not (time-less-p (current-time) buffer-display-time)))
          (error "Buffer assignment history was not updated"))
        (goto-char 6)
        (let ((mode-name '("Test" (:eval " Mode"))) (buffer-read-only t))
          (unless (and (condition-case nil (format-mode-line "" nil 'wrong) (wrong-type-argument t))
                       (condition-case nil (format-mode-line "" nil nil "wrong") (wrong-type-argument t))
                       (if noninteractive
                           (equal (format-mode-line "ignored") "")
                         (and (equal (format-mode-line "%b:%c:%C:%l:%i:%*:%+:%&:%%" 0)
                                     "mirimacs-display:1:2:2:7:%:*:*:%")
                              (equal (format-mode-line '("%b " mode-name " " mirimacs-menu-test
                                                         (buffer-read-only " RO" " RW")) 0)
                                     "mirimacs-display Test Mode %b RO")
                              (equal (format-mode-line '((6 "Hi") (-3 "%b") ":" (:eval "%b")) 0)
                                     "Hi    mir:mirimacs-display")
                              (equal (format-mode-line 'mirimacs-menu-untrusted 0) "")
                              (equal (format-mode-line '((:eval (error "bad")) "still here") 0)
                                     "still here")
                              (eq (get-text-property 0 'face (format-mode-line " " t)) 'mode-line-active)
                              (equal (text-properties-at 0 (format-mode-line
                                                             '((:propertize "Hello!" face bold)) 'mode-line))
                                     '(face (bold mode-line) mode-line-elt-no 3))
                              (not (text-properties-at 0 (format-mode-line (propertize "A" 'face 'bold) 0))))))
            (error "Wrong mode-line formatting or validation")))
        (unless noninteractive
          (insert (make-string 993 ?x))
          (unless (equal (format-mode-line "%I" 0) "1.0k")
            (error "Wrong mode-line size"))
          (insert (make-string 8950 ?x))
          (unless (equal (format-mode-line "%I" 0) "10k")
            (error "Wrong mode-line size rounding"))))
    (set-window-buffer win prior)
    (kill-buffer buffer)))

(let ((previous (window-display-table))
      (table (make-char-table 'display-table nil)))
  (unwind-protect
      (mirimacs-window-check
       (and (condition-case nil (window-display-table 2) (wrong-type-argument t))
            (eq (set-window-display-table nil table) table)
            (eq (window-display-table (selected-window)) table)
            (not (set-window-display-table (selected-window) nil))
            (not (window-display-table)))
       'display-table)
    (set-window-display-table nil previous)))

(let ((key (make-symbol "test-terminal-parameter")))
  (mirimacs-window-check
   (and (not (set-terminal-parameter nil key 8))
        (eq 8 (set-terminal-parameter (selected-frame) key 9))
        (eq 9 (cdr (assq key (terminal-parameters))))
        (eq 9 (terminal-parameter (frame-terminal) key))
        (eq 9 (set-terminal-parameter nil key nil)))
   'terminal-parameters))

(let* ((key (make-symbol "test-frame-parameter"))
       (value (list 42))
       (entry (cons key value))
       (width (frame-width))
       (height (frame-height)))
  (mirimacs-window-check
   (and (= width (display-pixel-width) (tty-display-pixel-width (frame-terminal)))
        (= height (display-pixel-height (selected-frame)) (tty-display-pixel-height))
        (null (modify-frame-parameters nil (list entry (cons key 'shadowed))))
        (eq (frame-parameter nil key) value)
        (let ((copy (assq key (frame-parameters))))
          (and (not (eq entry copy)) (eq (cdr copy) value)
               (progn (setcdr entry nil) (setcdr copy 5)
                      (eq value (frame-parameter nil key)))))
        (null (modify-frame-parameters nil '((width . 10) (height . 4))))
        (= width (frame-parameter nil 'width)) (= height (frame-parameter nil 'height))
        (condition-case nil (modify-frame-parameters 42 nil) (wrong-type-argument t))
        (condition-case nil (modify-frame-parameters nil '((key . 3) . 1)) (wrong-type-argument t))
        (condition-case nil (modify-frame-parameters nil (list 7 (cons key nil))) (wrong-type-argument t))
        (eq value (frame-parameter nil key))
        (null (set-frame-parameter (selected-frame) key nil))
        (not (frame-parameter nil key)))
   'frame-parameters))

(save-window-excursion
  (let* ((width (frame-text-width)) (height (frame-text-height))
         (right (split-window-right (/ width 3)))
         (minimum (frame-windows-min-size nil t nil t)))
    (unwind-protect
        (mirimacs-window-check
         (and (condition-case err (progn (set-frame-size nil (1+ width) 'bad) nil)
                (wrong-type-argument (equal err '(wrong-type-argument integerp bad))))
              (= width (frame-text-width))
              (condition-case nil (progn (set-frame-width nil (ash 1 31)) nil)
                (args-out-of-range t))
              (condition-case nil (progn (set-frame-height 'bad height) nil)
                (wrong-type-argument t))
              (let ((current-prefix-arg (+ 4 width))) (null (call-interactively 'set-frame-width)))
              (null (set-frame-height (selected-frame) (+ height 3) t t))
              (= (+ width 4) (frame-text-width) (nth 2 (window-edges right)))
              (= (+ height 3) (frame-text-height))
              (= (nth 3 (window-edges right)) (window-top-line (minibuffer-window)))
              (null (set-frame-size nil 1 height))
              (window-live-p right)
              (>= (window-total-width) (window-min-size nil t))
              (>= (window-total-width right) (window-min-size right t))
              (= minimum (frame-text-width)))
         'text-frame-resize)
      (set-frame-size nil width height))))

(mirimacs-window-check
 (and (null (frame-parent)) (null (frame-parent nil))
      (condition-case err (progn (frame-parent 42) nil)
        (wrong-type-argument (equal err '(wrong-type-argument frame-live-p 42))))
      (condition-case nil (progn (set-frame-parameter nil 'parent-frame (selected-frame)) nil)
        (error t))
      (null (frame-parent (selected-frame))))
 'frame-parent)

(let ((old (frame-parameter nil 'left-fringe)))
  (unwind-protect
      (mirimacs-window-check
       (and (null (set-frame-parameter nil 'left-fringe 4))
            (= 4 (frame-parameter nil 'left-fringe))
            (not (set-window-fringes nil 2 3 t t))
            (equal (window-fringes) '(0 0 nil nil))
            (condition-case nil (set-window-fringes 42 2) (wrong-type-argument t)))
       'text-window-fringes)
    (set-frame-parameter nil 'left-fringe old)))

(let ((old (frame-parameter nil 'foreground-color)))
  (mirimacs-window-check
   (and (stringp old) (equal old (face-foreground 'default))
        (stringp (frame-parameter nil 'background-color))
        (equal (frame-parameter nil 'background-color) (face-background 'default)))
   'initial-frame-colors)
  (unwind-protect
      (progn
        (set-frame-parameter nil 'foreground-color "red")
        (mirimacs-window-check (equal (face-foreground 'default) "red") 'frame-color))
    (set-frame-parameter nil 'foreground-color old)))

(mirimacs-window-check
 (and (force-window-update) (force-window-update (selected-window))
      (not (force-window-update 'invalid))
      (with-temp-buffer
        (not (or (force-window-update (current-buffer))
                 (force-window-update (buffer-name))))))
 'force-window-update)

(dolist (device (list nil (selected-frame) (frame-terminal)))
  ;; Batch Emacs has a hidden initial frame.
  (mirimacs-window-check
   (and (eq (terminal-live-p device) t) (equal (tty-type device) (tty-type))
        (eq (tty-top-frame device) (unless (frame-initial-p) (selected-frame))))
   'terminal))

(mirimacs-window-check
 (and (not (terminal-live-p 'invalid))
      (condition-case err (tty-type 'invalid)
        (wrong-type-argument (equal err '(wrong-type-argument terminal-live-p invalid))))
      (condition-case err (progn (tty-top-frame 'invalid) nil)
        (wrong-type-argument (equal err '(wrong-type-argument terminal-live-p invalid)))))
 'invalid-terminal)

(let ((saved (current-input-mode)))
  (unwind-protect
      (if (frame-initial-p)
          (mirimacs-window-check
           (and (null (set-quit-char ?\C-k))
                (null (set-quit-char nil))
                (equal saved (current-input-mode)))
           'batch-quit-character)
        (mirimacs-window-check
         (and (null (set-quit-char ?\C-k))
              (= (nth 3 (current-input-mode)) ?\C-k)
              (condition-case err (progn (set-quit-char ?λ) nil)
                (error (equal err '(error "QUIT must be an ASCII character"))))
              (null (set-input-mode nil t 'encoded))
              (equal (current-input-mode) '(nil t encoded ?\C-k))
              (null (set-input-mode t nil nil #x83))
              (= (nth 3 (current-input-mode)) ?\C-c)
              (null (set-input-mode t nil 0 #x83))
              (= (nth 3 (current-input-mode)) #x83))
         'tty-quit-character))
    (apply #'set-input-mode saved)))

(let ((coding (keyboard-coding-system)))
  (unwind-protect
      (mirimacs-window-check
       (and (condition-case nil (progn (send-string-to-terminal nil) nil)
              (wrong-type-argument t))
            (condition-case nil (progn (send-string-to-terminal "" 1) nil)
              (wrong-type-argument t))
            (null (send-string-to-terminal "" (selected-frame)))
            (condition-case nil (progn (set-keyboard-coding-system-internal 'bad-coding) nil)
              (coding-system-error t))
            (eq coding (keyboard-coding-system))
            (null (set-keyboard-coding-system-internal nil (frame-terminal)))
            (eq (keyboard-coding-system (selected-frame)) 'no-conversion))
       'terminal-io)
    (set-keyboard-coding-system-internal coding)))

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

(let ((old (current-buffer)) (test (generate-new-buffer "mirimacs-position")))
  (unwind-protect
      (progn
        (switch-to-buffer test)
        (insert "one\n二\tword\nthree")
        (goto-char 7)
        (set-window-start nil 5 t)
        (mirimacs-window-check
         (and (condition-case err (progn (posn-at-point 'bad) nil)
                (wrong-type-argument (equal err '(wrong-type-argument integer-or-marker-p bad))))
              (condition-case err (progn (posn-at-x-y -2 0) nil)
                (wrong-type-argument (equal err '(wrong-type-argument wholenump -2))))
              (condition-case err (progn (posn-at-x-y 0 0 'bad) nil)
                (wrong-type-argument (equal err '(wrong-type-argument frame-live-p bad))))
              (equal (mapcar (lambda (x) (posn-point (posn-at-x-y x 0))) '(0 1 2 3 7 8 9 13))
                     '(5 5 6 6 6 7 8 11))
              (eq (posn-window (posn-at-x-y 0 0)) (selected-window))
              (= (posn-point (posn-at-x-y 1 1)) 13)
              (= (window-end nil t) (point-max))
              (= (point) 7))
         'terminal-cells)
        ;; The hidden initial frame in batch Emacs has no visible text.
        (unless (frame-initial-p)
          (mirimacs-window-check
           (and (not (pos-visible-in-window-p 4))
                (not (posn-at-point (1+ (point-max))))
                (equal (pos-visible-in-window-p t nil t) '(5 1))
                (equal (pos-visible-in-window-p nil nil t) '(8 0))
                (let ((noninteractive t))
                  (and (not (frame-initial-p))
                       (pos-visible-in-window-p (point-marker))))
                (equal (posn-x-y (posn-at-point (point-marker))) '(8 . 0))
                (= (posn-point (posn-at-point)) 7))
           'terminal-visibility)))
    (switch-to-buffer old)
    (kill-buffer test)))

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

(with-temp-buffer
  (insert "abc\ndef")
  (goto-char 2)
  (dolist (step '((-4 0 1) (1 1 5) (1 0 8) (0 0 5) (-3 -1 1) (4 1 8)))
    (unless (and (= (vertical-motion (car step)) (nth 1 step)) (= (point) (nth 2 step)))
      (error "Vertical motion failed for %S" step)))
  (unless (and (= (count-screen-lines) 2)
               (condition-case err (vertical-motion '(nil . 0))
                 (wrong-type-argument (eq (cadr err) 'numberp)))
               (condition-case err (vertical-motion '(0 . bad))
                 (wrong-type-argument (eq (cadr err) 'fixnump)))
               (condition-case err (vertical-motion 0 42)
                 (wrong-type-argument (eq (cadr err) 'window-live-p)))
               (condition-case nil (move-to-window-line 1) (error t))
               (= (vertical-motion 0) 0))
    (error "Vertical motion or recovery failed"))
  (goto-char (point-max))
  (insert "\n")
  (unless (and (= (count-screen-lines) 2)
               (= (count-screen-lines nil nil t) 3)
               (= (vertical-motion -10) -2) (= (point) 1))
    (error "Final visible newline counted incorrectly"))
  (narrow-to-region 2 7)
  (unless (and (= (vertical-motion 0) 0) (= (point) 2)
               (= (vertical-motion 1) 1) (= (point) 5)
               (= (vertical-motion 3) 0) (= (point) 7)
               (= (count-screen-lines) 2))
    (error "Vertical motion escaped narrowing")))
(save-window-excursion
  (with-temp-buffer
    (switch-to-buffer (current-buffer))
    (let ((height (window-body-height)))
      (dotimes (i (* height 3)) (insert "0123456789\n"))
      (goto-char 1)
      (set-window-start nil 1)
      (unless (and (= (move-to-window-line 1) 1) (= 12 (point))
                   (= (move-to-window-line nil) (/ height 2))
                   (= (point) (1+ (* 11 (/ height 2))))
                   (= (move-to-window-line -1) (1- height))
                   (= (move-to-window-line (+ 2 height)) (+ 2 height))
                   (= (point) (1+ (* 11 (+ 2 height)))))
        (error "Movement from a window origin failed")))
    (erase-buffer)
    (insert "a\tbcd\nA界B\ndef")
    (goto-char 1)
    (dolist (step '(((2 . 0) 0 1 2) ((2 . 1) 1 7 8) ((1.7 . 1) 1 11 13)))
      (unless (and (= (vertical-motion (car step)) (nth 1 step))
                   (= (point) (nth (if noninteractive 2 3) step)))
        (error "Wrong screen position after %S" step)))
    (goto-char 1)
    (let ((width (window-body-width)))
      (unless (and (commandp 'scroll-left)
                   (equal (interactive-form 'scroll-right) '(interactive "^P\np"))
                   (= (set-window-hscroll nil 0) 0)
                   (= (scroll-left) (- width 2))
                   (= (scroll-right) 0)
                   (= (scroll-right -2) 2)
                   (= (scroll-left 3 t) 5) (= (scroll-left -2 t) 3)
                   (= (scroll-right '(4)) 0)
                   (= (scroll-left '(4)) 4)
                   (= (scroll-left '-) 3)
                   (= (scroll-left most-positive-fixnum) most-positive-fixnum)
                   (= (scroll-right most-positive-fixnum t) 0)
                   (condition-case err (set-window-hscroll nil 2.5)
                     (wrong-type-argument (eq (cadr err) 'fixnump)))
                   (= (set-window-hscroll nil 2) 2) (= (window-hscroll) 2)
                   (save-window-excursion (scroll-left 2 t))
                   (= (window-hscroll) 2)
                   (= (point) 1))
        (error "Horizontal scrolling, prefix arguments or restoration failed"))
      (set-window-hscroll nil 0))))

;; A live window stays with its buffer across a swap. Its remembered
;; start comes from the previous display, even for a temporary buffer.
(save-window-excursion
  (with-temp-buffer
    (let ((a (current-buffer)) (main (selected-window)) (side (split-window)))
      (insert "one\ntwo\nthree")
      (set-window-buffer main a)
      (set-window-start main 6)
      (set-window-buffer main a)
      (set-window-start main 2)
      (narrow-to-region 3 10)
      (goto-char 8)
      (with-temp-buffer
        (let ((b (current-buffer)))
          (insert "αβγδε\nζη")
          (goto-char 4)
          (set-window-buffer side b)
          (set-window-start side 3)
          (set-window-point side 5)
          (buffer-swap-text a)
          (mirimacs-window-check
           (and (eq (window-buffer main) a) (= (window-start main) 6)
                (= (window-point main) 4) (eq (window-buffer side) b)
                (= (window-start side) 1) (= (window-point side) (point-min) 3)
                (= (point) 8))
           'swap-window-markers)
          (insert "!")
          (mirimacs-window-check
           (and (= (window-point main) 4) (= (window-point side) 3))
           'swap-window-edit))))))

;; Reassigning the same buffer remembers the unrounded start. Unless
;; KEEP-MARGINS is set it also resets window point and clipping.
(save-window-excursion
  (with-temp-buffer
    (let ((a (current-buffer)) (main (selected-window)) (side (split-window)))
      (insert "one\ntwo\nthree\nfour\n")
      (goto-char 4)
      (set-window-buffer main a)
      (set-window-buffer side a)
      (set-window-start side 3)
      (set-window-point side 7)
      (set-window-hscroll side 3)
      (narrow-to-region 5 17)
      (set-window-buffer side a t)
      (mirimacs-window-check
       (and (= (window-start side) 3) (= (window-point side) 7) (= (window-hscroll side) 3))
       'same-buffer-keep)
      (set-window-buffer side a)
      (mirimacs-window-check
       (and (= (window-start side) 5) (= (window-point side) 5) (zerop (window-hscroll side)))
       'same-buffer-reset)
      (with-temp-buffer
        (insert "abcdefg")
        (buffer-swap-text a)
        (mirimacs-window-check (= (window-start main) 3) 'same-buffer-remembered))
      (goto-char 1)
      (insert "++\n")
      (mirimacs-window-check (= (window-start main) 6) 'start-shift-before-redisplay))))

;; Numeric starts use the displayed buffer's restriction, even when
;; another buffer is current. Recenter uses the accessible line start.
(save-window-excursion
  (with-temp-buffer
    (let ((main (selected-window)) (side (split-window)))
      (insert "one\ntwo\nthree\nfour\n")
      (set-window-buffer main (current-buffer))
      (set-window-buffer side (current-buffer))
      (narrow-to-region 6 13)
      (with-temp-buffer
        (set-window-start main 1)
        (set-window-start side 19))
      (mirimacs-window-check (and (= (window-start main) (point-min))
                                  (= (window-start side) (point-max)))
                             'restricted-window-start)
      (goto-char 7)
      (set-window-start main 7)
      (recenter 0)
      (mirimacs-window-check (and (= (window-start main) (point-min)) (= (point) 7))
                             'recenter-start))))

;; A Help buffer need not be named *Help*. An explicit display action
;; still takes precedence over the editor's default.
(save-window-excursion
  (with-temp-buffer
    (help-mode)
    (let ((main (selected-window)) (help (display-buffer (current-buffer))))
      (mirimacs-window-check
       (and (window-live-p help) (not (eq main help)) (eq main (selected-window))
            (eq main (display-buffer (current-buffer) '(display-buffer-same-window))))
       'help-display))))

'window-ok
