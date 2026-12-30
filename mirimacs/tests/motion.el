;;; Word and literal search behavior shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-motion-check (ok name)
  (if (not ok) (error "Motion test failed: %s" name)))

(let ((tab-width 3) (ctl-arrow nil)
      (char-width-table (copy-sequence char-width-table)))
  (aset char-width-table ?λ 3)
  (mirimacs-motion-check
   (and (= (char-width ?\t) 3)
        (= (char-width ?λ) 3)
        (condition-case nil (progn (char-width -1) nil) (wrong-type-argument t))
        (= (string-width (compose-chars ?a ?b ?c)) 1)
        (= (string-width "ab\tc\n") 6)
        (= (string-width "\1") 4)
        (= (string-width "aλbc" 1 -1) 4)
        (condition-case nil (string-width "abc" 'bad) (wrong-type-argument t))
        (condition-case nil (string-width "abc" -4) (args-out-of-range t))
        (= (string-width "á界") 3))
   'string-width))

(require 'disp-table)
(let ((buffer-display-table (make-display-table)))
  (aset buffer-display-table ?x [?a ?界])
  (mirimacs-motion-check
   (and (= (char-width ?x) 3) (= (string-width "axa") 5))
   'display-table-width))

(with-temp-buffer
  (insert "one_two!")
  (goto-char 1)
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?_ "w" table)
    (with-syntax-table table
      (mirimacs-motion-check (and (forward-word) (= (point) 8)) 'local-word))
    (mirimacs-motion-check (and (forward-word -1) (= (point) 5)) 'restored-word)))

(with-temp-buffer
  (insert "éabc")
  (goto-char 1)
  (let ((find-word-boundary-function-table (make-char-table nil #'ignore)))
    ;; A nil result consumes just the character passed to the handler.
    (mirimacs-motion-check
     (and (forward-word 2) (= (point) 3)
          (backward-word-strictly) (bobp)
          (forward-word-strictly) (eobp)
          (backward-word 2) (= (point) 3))
     'strict-word)))

(with-temp-buffer
  (insert "  one_two café 東京 😀😀!abc界  ")
  (goto-char 1)
  (mirimacs-motion-check (and (forward-word 0) (= (point) 1)
                               (forward-word) (= (point) 6)
                               (forward-word 2) (= (point) 15)
                               (forward-word) (= (point) 18)
                               (forward-word) (= (point) 21)
                               (forward-word) (= (point) 25)
                               (forward-word) (= (point) 26)) 'words)
  (mirimacs-motion-check (and (not (forward-word)) (eobp)
                               (forward-word -1) (= (point) 25)
                               (forward-word -3) (= (point) 16)
                               (not (forward-word -6)) (bobp)) 'word-edges))

(with-temp-buffer
  (insert "Ab.😀!\n東京 ab.😀\n東京")
  (delete-region 5 6)
  (goto-char 1)
  (let ((case-fold-search t) (gap (gap-position)))
    (mirimacs-motion-check
     (and (= (search-forward "ab.😀\n東") 7)
          (equal (match-data t) (list 1 7 (current-buffer)))
          (= (search-backward "Ab.😀\n東") 1)
          (= (gap-position) gap)) 'gap)
    (mirimacs-motion-check
     (and (= (search-forward "ab." nil nil 2) 12)
          (= (match-beginning 0) 9) (= (match-end 0) 12)
          (= (search-forward "AB." nil nil -2) 1)
          (= (search-backward "AB." nil nil -1) 4)) 'counts))
  (let ((case-fold-search nil))
    (goto-char 1)
    (mirimacs-motion-check (and (= (search-forward "ab.") 12)
                                 (not (search-backward "Abx" nil t))
                                 (= (point) 12)) 'literal))
  (let ((inhibit-changing-match-data t))
    (mirimacs-motion-check (and (= (search-forward "東京") 16)
                                 (= (match-beginning 0) 9)) 'preserve))
  (mirimacs-motion-check
   (and (not (search-backward "東京" (copy-marker 15) t)) (= (point) 16)
        (= (search-backward "東京" 14) 14)
        (not (search-forward "東京" 15 'move)) (= (point) 15)
        (= (search-forward "" nil nil 3) 15)
        (= (search-forward "abc" nil nil 0) 15)
        (equal (match-data t) (list 15 15 (current-buffer)))) 'bound)
  (mirimacs-motion-check
   (and (condition-case nil (search-forward "missing") (search-failed t))
        (condition-case nil (search-forward "東" 1 t) (error t))
        (= (point) 15)) 'failure))

(with-temp-buffer
  (insert "aaaaab Éclair aaaaab")
  (goto-char 1)
  (let ((case-fold-search t))
    (mirimacs-motion-check
     (and (= (search-forward "aaab") 7)
          (= (search-forward "éclair") 14)
          (= (search-forward "aaab") (point-max))
          (= (search-backward "aaab" nil nil 2) 3)
          (not (search-forward "aaa" 7 t 2)) (= (point) 3)) 'prefixes)))

'motion-ok
