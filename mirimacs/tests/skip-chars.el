;;; Character set and prefix motion shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-skip-check (ok name)
  (if (not ok) (error "Skip test failed: %s" name)))

(with-temp-buffer
  (insert " \taβ!γ😀]\n")
  (delete-region 5 6)
  (goto-char 1)
  (let ((case-fold-search t) (gap (gap-position)))
    (mirimacs-skip-check
     (and (= (skip-chars-forward " \t" (copy-marker 2)) 1)
          (= (skip-chars-forward " \t") 1)
          (= (skip-chars-forward "A-Z") 0)
          (= (skip-chars-forward "a-zα-ω😀]") 5)
          (= (skip-chars-forward "^]") 1) (eobp)
          (= (skip-chars-backward "^\t") -6)
          (= (skip-chars-backward " \t" 4) 0)
          (= (skip-chars-backward " \t" -1) -2) (bobp)
          (= (skip-chars-forward "^" 99) 8)
          (= (skip-chars-backward "") 0) (= (gap-position) gap)) 'gap)))

(with-temp-buffer
  (insert "^a-b\\]!")
  (goto-char 1)
  (mirimacs-skip-check
   (and (= (skip-chars-forward "\\^a\\-b\\\\]") 6)
        (= (skip-chars-backward "z-a") 0)
        (= (skip-chars-backward "]\\") -1)
        (= (skip-chars-backward "^-") -2)
        (= (skip-chars-backward "[:a-") -2)) 'quotes))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?_ "w")
  (modify-syntax-entry ?! " ")
  (insert "A9é_! \t\n")
  (goto-char 1)
  (mirimacs-skip-check
   (and (condition-case nil (skip-chars-forward nil) (wrong-type-argument t))
        (condition-case nil (skip-chars-backward "a" t) (wrong-type-argument t))
        (condition-case nil (skip-chars-forward "a" (make-marker)) (error t))
        (condition-case nil (skip-chars-forward "A[:bad:]") (error t))
        (bobp) (= (skip-chars-forward "[:alnum:]") 3)
        (= (skip-chars-forward "[:word:]") 1)
        (= (skip-chars-forward "[:space:]") 4)
        (= (skip-chars-backward "[:blank:]\n") -3)
        (= (skip-chars-backward "^[:digit:]") -3)
        (= (skip-chars-backward "[:xdigit:]") -2)) 'classes))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?~ "'")
  (modify-syntax-entry ?# "  p")
  (modify-syntax-entry ?@ "/")
  (insert "~##\\~#@\\~##")
  (mirimacs-skip-check
   (and (not (backward-prefix-chars)) (= (point) 9)
        (goto-char 7) (not (backward-prefix-chars)) (= (point) 6)
        (goto-char 4) (not (backward-prefix-chars)) (bobp)
        (not (backward-prefix-chars)) (bobp)) 'prefix))

'skip-chars-ok
