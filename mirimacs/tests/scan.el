;;; Balanced scans shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-scan-check (ok name)
  (unless ok (error "Balanced scan failed: %s" name)))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?' "'")
  (insert "ELISP> '(a [界 \"x\\\" )\"] \\) b) foo\\ bar 'three")
  ;; Split the escaped quote across the gap.
  (goto-char 18)
  (insert "X")
  (delete-region 18 19)
  (mirimacs-scan-check
   (and (= (scan-sexps 8 1) 29) (= (scan-sexps 8 2) 38)
        (= (scan-sexps (point-max) -1) 39) (= (scan-sexps (point-max) -2) 30)
        (= (scan-sexps 30 -1) 9) (= (scan-sexps 15 1) 22) (= (scan-sexps 22 -1) 15)
        (null (scan-sexps 8 4)) (= (point) 18)) 'sexps)
  (mirimacs-scan-check
   (and (= (scan-lists 1 1 0) 29) (= (scan-lists (point-max) -1 0) 9)
        (= (scan-lists 1 1 -2) 13) (= (scan-lists (point-max) -1 -2) 22)
        (= (scan-lists 13 1 2) 29) (= (scan-lists 14 -1 2) 9)
        (null (scan-lists 1 2 0)) (= (point) 18)) 'depth)
  (narrow-to-region 12 23)
  (mirimacs-scan-check
   (and (= (scan-sexps 0 0) 12) (= (scan-lists 99 0 1) 23)
        (= (scan-sexps 1 1) 23) (= (scan-sexps 99 -1) 12)
        (null (scan-sexps 1 2)) (= (point) 18)) 'restriction))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?\; "<")
  (modify-syntax-entry ?\n ">")
  (modify-syntax-entry ?/ ". 124")
  (modify-syntax-entry ?* ". 23bn")
  (insert "(x ; ) (\n /* ( /* ) */ ) */ z)")
  (goto-char 2)
  (let ((parse-sexp-ignore-comments t))
    (mirimacs-scan-check
     (and (= (scan-sexps 1 1) (point-max)) (= (scan-lists (point-max) -1 0) 1)
          (= (scan-sexps 3 1) 30) (= (scan-sexps 29 -1) 2) (= (point) 2)) 'comments))
  (let ((parse-sexp-ignore-comments nil))
    (mirimacs-scan-check (= (scan-lists 1 1 0) 7) 'literal-comments)))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?界 ".")
  (modify-syntax-entry ?$ "$")
  (insert "a界b $$x(y)$$ A(]B")
  (mirimacs-scan-check
   (and (= (scan-sexps 1 1) 2)
        (let ((multibyte-syntax-as-symbol t)) (= (scan-sexps 1 1) 4))
        (= (scan-sexps 5 1) 13) (= (scan-sexps 13 -1) 5)
        (= (scan-lists 5 1 0) 11)) 'syntax)
  (put-text-property 14 15 'syntax-table (string-to-syntax "|"))
  (put-text-property 17 18 'syntax-table (string-to-syntax "|"))
  (let ((parse-sexp-lookup-properties t))
    (mirimacs-scan-check
     (and (= (scan-sexps 14 1) 18) (= (scan-sexps 18 -1) 14)
          (null (scan-lists 14 1 0))) 'properties)))

(with-temp-buffer
  (insert "a) b(")
  (mirimacs-scan-check
   (and (condition-case err (scan-sexps 1 2) (scan-error (equal (cddr err) '(2 3))))
        (condition-case err (scan-sexps 6 -1) (scan-error (equal (cddr err) '(5 5))))
        (condition-case err (scan-lists 5 1 0) (scan-error (equal (cddr err) '(5 6))))
        (condition-case nil (scan-sexps (point-marker) 1) (wrong-type-argument t))
        (condition-case nil (scan-sexps 1 nil) (wrong-type-argument t))
        (condition-case nil (scan-lists 1 0 'bad) (wrong-type-argument t))
        (= (point) 6) (= (scan-sexps 1 1) 2)) 'errors)
  (insert "\"")
  (mirimacs-scan-check
   (and (condition-case nil (scan-sexps 6 1) (scan-error t))
        (progn (insert "\")") (= (scan-sexps 5 1) (point-max)))) 'recovery))

'scan-ok
