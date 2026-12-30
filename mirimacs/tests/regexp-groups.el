;;; Explicit, implicit and shy groups in GNU Emacs 31.1. -*- lexical-binding: t; -*-

(let ((case-fold-search nil))
  (dolist (test '(("\\(?4:a\\)\\(?2:b\\)\\(c\\)" "😀abc" (1 4 nil nil 2 3 nil nil 1 2 3 4))
                  ("\\(?:\\(?2:a\\)\\|\\(?2:b\\)\\)\\(c\\)" "bc" (0 2 nil nil 0 1 1 2))
                  ("\\(?1:a\\)\\(?1:b\\)\\1" "abb" (0 3 1 2))
                  ("\\(?3:😀\\)\\31" "😀😀1" (0 3 nil nil nil nil 0 1))
                  ("\\(?256:a\\)\\(b\\)" "ab" (0 2))))
    (unless (and (string-match (car test) (cadr test))
                 (equal (match-data) (nth 2 test)))
      (error "Wrong match data for %S, got %S" test (match-data))))
  (dolist (pattern '("\\(?0:x\\)" "\\(?01:x\\)" "\\(?1:\\(?1:a\\)\\)"
                     "\\(?2:\\2\\)" "\\(?:a\\)\\1" "\\(?2:a\\)\\3"))
    (unless (condition-case nil (progn (string-match pattern "a") nil)
              (invalid-regexp t))
      (error "Should reject %S" pattern)))
  (unless (and (string-match "\\(?2:b\\)" "ab")
               (equal (match-data) '(1 2 nil nil 1 2)))
    (error "Failed to recover after invalid group")))

'regexp-groups-ok
