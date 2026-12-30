;;; Incremental syntax parsing shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-parse-check (ok name)
  (unless ok (error "Syntax parsing failed: %s" name)))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?\; "<")
  (modify-syntax-entry ?\n ">")
  (modify-syntax-entry ?' "'")
  (insert "ELISP> '(a [界 \"x\\\" )\"] ; )\n \\) b))")
  ;; Leave the gap inside a string, just before an escaped quote.
  (goto-char 18)
  (insert "X")
  (delete-region 18 19)
  (let* ((prompt (copy-marker 8))
         (partial (parse-partial-sexp prompt (copy-marker 18))))
    (mirimacs-parse-check
     (and (= (point) 18)
          (equal partial '(2 12 13 34 nil t 0 nil 15 (9 12) 9))
          (equal (parse-partial-sexp (point) (point-max) nil nil partial 'syntax-table)
                 '(2 12 nil nil nil nil 2 nil nil (9 12) nil))
          (= (point) 22) (equal (nth 9 partial) '(9 12))) 'resume-string)
    (mirimacs-parse-check
     (and (parse-partial-sexp prompt (point-max) nil t) (= (point) 9)
          (equal (parse-partial-sexp prompt (point-max) nil nil nil t)
                 '(1 9 12 nil t nil 0 nil 24 (9) nil))
          (= (point) 25)
          (equal (parse-partial-sexp prompt (point-max) 0)
                 '(0 nil 9 nil nil nil 0 nil nil nil nil))
          (= (point) 34)
          (equal (parse-partial-sexp prompt (point-max))
                 '(-1 nil 9 nil nil nil -1 nil nil nil nil))) 'stops)
    (mirimacs-parse-check
     (and (condition-case nil (parse-partial-sexp 2 1) (error t))
          (condition-case nil (parse-partial-sexp 0 1) (args-out-of-range t))
          (condition-case nil (parse-partial-sexp 1 1 'bad) (wrong-type-argument t))
          (condition-case nil (parse-partial-sexp 1 1 nil nil 'bad) (wrong-type-argument t))
          (equal (parse-partial-sexp prompt prompt)
                 '(0 nil nil nil nil nil 0 nil nil nil nil))
          (= (point) prompt)) 'recovery)))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?/ ". 124")
  (modify-syntax-entry ?* ". 23bn")
  (insert "/* ( /*x*/ ) */q")
  (let* ((start (parse-partial-sexp 1 2))
         (nested (parse-partial-sexp 2 10 nil nil start)))
    (mirimacs-parse-check
     (and (= (nth 10 start) (car (string-to-syntax ". 124")))
          (= (nth 4 nested) 2) (= (nth 7 nested) 1) (= (nth 8 nested) 1)
          (equal nested (parse-partial-sexp 1 10))
          (equal (parse-partial-sexp 10 (point-max) nil nil nested)
                 '(0 nil 16 nil nil nil 0 nil nil nil nil))) 'comment-pairs))
  (goto-char 1)
  (mirimacs-parse-check
   (and (forward-comment 1) (= (point) 16)
        (forward-comment -1) (bobp)) 'nested-motion))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?\; "<")
  (modify-syntax-entry ?\n ">")
  (insert "  ;x\n ;y\n  a ;z")
  (goto-char 1)
  (mirimacs-parse-check
   (and (forward-comment 0) (bobp)
        (forward-comment 2) (= (point) 10)
        (not (forward-comment (point-max))) (= (point) 12)
        (forward-comment -1) (= (point) 7)
        (forward-comment -1) (= (point) 3)
        (not (forward-comment -1)) (bobp)
        (condition-case nil (forward-comment nil) (wrong-type-argument t))
        (let ((forward-comment-function (lambda (n) (list n))))
          (equal (forward-comment -3) '(-3)))) 'comment-motion)
  (goto-char 13)
  (mirimacs-parse-check (and (not (forward-comment 1)) (eobp)) 'unfinished)
  (erase-buffer)
  (insert ";\\\n(")
  (mirimacs-parse-check
   (and (= (car (parse-partial-sexp 1 5)) 1)
        (let ((comment-end-can-be-escaped t))
          (nth 4 (parse-partial-sexp 1 5)))) 'escape-comment-end))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?/ ". 124b")
  (modify-syntax-entry ?* ". 23")
  (insert "\\/*/")
  (mirimacs-parse-check
   (equal (parse-partial-sexp 1 (point-max)) '(0 nil nil nil t nil 0 nil 2 nil nil))
   'escaped-comment-prefix))

(with-temp-buffer
  (insert "x(]y")
  (put-text-property 1 2 'syntax-table (string-to-syntax "|"))
  (put-text-property 4 5 'syntax-table (string-to-syntax "|"))
  (let ((parse-sexp-lookup-properties t))
    (mirimacs-parse-check
     (and (eq (nth 3 (parse-partial-sexp 1 3)) t)
          (= (car (parse-partial-sexp 1 3)) 0)
          (equal (parse-partial-sexp 1 5) '(0 nil 1 nil nil nil 0 nil nil nil nil)))
     'syntax-properties))
  (let ((parse-sexp-lookup-properties nil))
    (mirimacs-parse-check (= (car (parse-partial-sexp 1 3)) 1) 'syntax-table)))

'parse-ok
