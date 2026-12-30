;;; Horizontal movement by display width.  -*- lexical-binding: t; -*-
(dolist (tabs '(t nil))
  (with-temp-buffer
    (insert "x\tY\n界X")
    (let ((tab-width 4) (indent-tabs-mode tabs))
      (unless (and (= (move-to-column 1 t) 2) (= (point) 6)
                   (= (move-to-column 0) 0) (= (point) 5))
        (error "Wide character split or movement left the current line"))
      (goto-char 2)
      (unless (and (= (move-to-column 2) 4) (= (point) 3)
                   (= (move-to-column 2 'split) 2) (= (current-column) 2)
                   (equal (buffer-string) (if tabs "x \tY\n界X" "x   Y\n界X"))
                   (= (move-to-column 9 'split) 5) (eolp)
                   (= (move-to-column 9 t) 9) (= (current-column) 9) (eolp)
                   (equal (buffer-string) (if tabs "x \tY\t \n界X" "x   Y    \n界X")))
        (error "Tab splitting or extending a short line failed")))))

(with-temp-buffer
  (insert "\txyz\tEnd")
  (put-text-property 2 5 'invisible t)
  (goto-char 1)
  (unless (and (= (move-to-column 8) 8) (= (point) 5)
               (= (move-to-column 12 t) 12) (= (point) 9) (= (current-column) 12)
               (equal (buffer-string) "\txyz    \tEnd"))
    (error "Movement split a hidden span instead of the visible tab")))

(with-temp-buffer
  (insert "xabcZ")
  (overlay-put (make-overlay 2 5) 'invisible 'fold)
  (unless (and (= (move-to-column 1) 1) (= (point) 5) (= (current-column) 1)
               (let ((buffer-invisibility-spec '((fold . t))))
                 (and (= (move-to-column 1) 1) (= (point) 2))))
    (error "Invisible overlay or ellipsis moved point incorrectly")))

(with-temp-buffer
  (insert "a\C-aX")
  (unless (and (condition-case err (move-to-column -1)
                 (wrong-type-argument (eq (cadr err) 'wholenump)))
               (= (move-to-column 2) 3)
               (let ((ctl-arrow nil)) (= (move-to-column 2 t) 5))
               (equal (buffer-string) "a\C-aX"))
    (error "Column validation or control-character width failed")))
'move-column-ok
