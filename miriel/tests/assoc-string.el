;;; Matching returns the original element, including non-pairs.  -*- lexical-binding: t; -*-
(let* ((pair (cons 'Alpha 42)) (xs (list 3 pair 'alpha "beta")) (cycle (list 'a)))
  (setcdr cycle cycle)
  (list (eq (assoc-string "alpha" xs t) pair)
        (eq (assoc-string 'beta xs) (nth 3 xs))
        (assoc-string "alpha" xs)
        (assoc-string "BETA" xs)
        (assoc-string 'x '(a . b))
        (assoc-string 42 nil)
        (condition-case err (assoc-string 42 xs) (error (car err)))
        ;; Test miriel's cycle protection only. Emacs can loop on a miss.
        (when (fboundp 'miriel-build-target)
          (condition-case err (assoc-string 'b cycle) (error (car err))))
        (eq (assoc-string 'a cycle) 'a)))
