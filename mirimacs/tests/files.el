;;; File visits and undo in the mounted editor.  -*- lexical-binding: t; -*-
(defun mirimacs-test-visited-seconds ()
  (time-convert (visited-file-modtime) 'integer))

(unless (and (file-regular-p (buffer-file-name))
             (not (file-regular-p "/sub"))
             (not (file-regular-p "/sub/missing"))
             (equal (locate-file "one" '("/sub") '(".txt") '(readable writable executable))
                    (buffer-file-name))
             (not (locate-file "sub" '("/") nil 'executable))
             (not (locate-file "missing" '("/sub") nil 'writable)))
  (error "Combined access predicates on the mounted filesystem failed"))

(dolist (edit (list (lambda () (insert "x"))
                    (lambda () (subst-char-in-region 1 (point-max) ?e ?E))
                    (lambda () (put-text-property 1 2 'face 'bold))))
  (let ((before (buffer-string)) (buffer-undo-list nil))
    (save-excursion
      (funcall edit)
      (unless (buffer-modified-p) (error "Edit left the visited file unchanged"))
      (primitive-undo 1 buffer-undo-list))
    (unless (and (equal before (buffer-string)) (not (buffer-modified-p)))
      (error "Undo did not restore the visited file"))))
