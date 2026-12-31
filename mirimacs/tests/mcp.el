;; Submit this unmarked file first, then evaluate the same text as lexical REPL input.
(if lexical-binding
    (princ (buffer-string))
  (unless (and after-init-time (equal (buffer-name) "*scratch*")
               (equal default-directory "/") (equal (expand-file-name "~/") "/"))
    (error "Expected an initialized editor at the project root"))
  (insert-file-contents "one.txt")
  (goto-char (point-max))
  (insert "!")
  (require 'radix-tree))
