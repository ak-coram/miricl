;;; Syntax tables and motion shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-syntax-check (ok name)
  (if (not ok) (error "Syntax test failed: %s" name)))

(let ((classes " .w_()'\"$\\/<>@!|") (i 0))
  (while (< i (length classes))
    (let* ((c (aref classes i)) (raw (string-to-syntax (string c))))
      (mirimacs-syntax-check
       (and (= c (syntax-class-to-char i))
            (if (= c ?@) (not raw) (= (syntax-class raw) i))) 'class))
    (setq i (1+ i))))

(mirimacs-syntax-check
 (and (equal (string-to-syntax "-") (string-to-syntax " "))
      (equal (string-to-syntax "(界") (cons 4 ?界))
      (equal (string-to-syntax ". 14") '(#x090001))
      (equal (string-to-syntax "< 23bnc") '(#xe6000b))
      (condition-case nil (syntax-class-to-char 16) (args-out-of-range t))
      (condition-case nil (string-to-syntax "") (error t))) 'descriptor)

;; describe-char looks up the syntax in one buffer and explains it in another.
(with-temp-buffer
  (insert "x")
  (setq-local parse-sexp-lookup-properties t)
  (put-text-property 1 2 'syntax-table (string-to-syntax "(界"))
  (let ((entry (syntax-after 1)))
    (with-temp-buffer
      (insert "[]")
      (goto-char 2)
      (mirimacs-syntax-check
       (and (eq entry (internal-describe-syntax-value entry))
            (eq (char-after) ?\])
            (equal (buffer-string) "[(界\twhich means: open, matches 界]"))
       'describe-match))))

(with-temp-buffer
  (let ((text-quoting-style 'straight))
    (internal-describe-syntax-value (string-to-syntax ". nbc32p"))
    (mirimacs-syntax-check
     (equal (buffer-string)
            (concat ". 23pbcn\twhich means: punctuation,"
                    "\n\t  is the second character of a comment-start sequence,"
                    "\n\t  is the first character of a comment-end sequence"
                    " (comment style b) (comment style c) (nestable),"
                    "\n\t  is a prefix character for 'backward-prefix-chars'"))
     'describe-flags)))

(dolist (entry (list nil (make-char-table nil) '(16) '(4 . -1) 'bad))
  (with-temp-buffer
    (mirimacs-syntax-check
     (and (eq entry (internal-describe-syntax-value entry))
          (equal (buffer-string) (cond ((null entry) "default")
                                       ((char-table-p entry) "deeper char-table ...")
                                       (t "invalid"))))
     'describe-other)))

(with-temp-buffer
  (let* ((std (standard-syntax-table))
         (parent (make-syntax-table))
         (child (make-syntax-table parent)))
    (mirimacs-syntax-check
     (and (eq (syntax-table) std) (syntax-table-p std)
          (not (syntax-table-p (make-char-table nil)))
          (eq (char-table-parent parent) std)
          (eq (char-table-parent child) parent)
          (eq (char-table-parent (copy-syntax-table)) std)
          (equal (mapcar #'char-syntax '(?a ?5 ?- ?% ?! ?\t ?\\ ?\"))
                 '(?w ?w ?_ ?w ?. 32 ?\\ ?\"))
          (= (matching-paren ?\() ?\)) (not (matching-paren ?!))) 'standard)
    (modify-syntax-entry '(?a . ?c) "_" parent)
    (mirimacs-syntax-check (eq (set-syntax-table child) child) 'select)
    (modify-syntax-entry ?b ".")
    (let ((copy (copy-syntax-table child)))
      (mirimacs-syntax-check
       (and (equal (mapcar #'char-syntax '(?a ?b ?c ?d)) '(?_ ?. ?_ ?w))
            (not (modify-syntax-entry ?b "@"))
            (= (char-syntax ?b) ?_)
            (eq (char-table-parent copy) parent)
            (= (with-syntax-table copy (char-syntax ?b)) ?.)
            (eq (syntax-table) child)) 'inherit))
    (modify-syntax-entry ?$ "(^" parent)
    (mirimacs-syntax-check
     (and (= (matching-paren ?$) ?^)
          (with-temp-buffer (eq (syntax-table) std))
          (eq (catch 'saved (with-syntax-table parent (throw 'saved (syntax-table)))) parent)
          (eq (syntax-table) child)) 'restore)
    (mirimacs-syntax-check
     (and (condition-case nil (set-syntax-table 1) (wrong-type-argument t))
          (condition-case nil (copy-syntax-table (make-char-table nil)) (wrong-type-argument t))
          (condition-case nil (modify-syntax-entry nil "_") (wrong-type-argument t))
          (condition-case nil (modify-syntax-entry '(97 . -1) "_") (wrong-type-argument t))
          (condition-case nil (modify-syntax-entry ?$ "q") (error t))
          (eq (syntax-table) child) (= (matching-paren ?$) ?^)) 'recovery)))

(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?_ "w")
  (insert "  a_!b界?!")
  (delete-region 5 6)
  (goto-char 1)
  (mirimacs-syntax-check
   (and (= (syntax-class (syntax-after 4)) 2) (not (syntax-after (point-max)))
        (= (skip-syntax-forward "-") 2)
        (= (skip-syntax-forward "w" (copy-marker 6)) 3)
        (= (skip-syntax-forward "^.") 1)
        (= (skip-syntax-forward "." 100) 2) (eobp)
        (= (skip-syntax-backward "^w") -2)
        (= (skip-syntax-backward "w") -4) (= (point) 3)
        (= (skip-syntax-backward " " 4) 0)
        (= (skip-syntax-backward " " 0) -2) (bobp)) 'motion))

(with-temp-buffer
  (insert "abc")
  (let ((syntax-propertize-function
         (lambda (start end) (put-text-property start end 'syntax-table (string-to-syntax ".")))))
    (syntax-propertize (point-max))
    (mirimacs-syntax-check (equal (get-text-property 1 'syntax-table) (string-to-syntax "."))
                           'initial-properties)
    (with-temp-buffer
      (insert "x")
      (syntax-propertize (point-max))
      (mirimacs-syntax-check (get-text-property 1 'syntax-table) 'other-buffer))
    (goto-char 2)
    (insert "!")
    (syntax-propertize (point-max))
    (mirimacs-syntax-check (get-text-property 2 'syntax-table) 'after-edit)))

(with-temp-buffer
  (insert "a!b")
  (setq-local parse-sexp-lookup-properties t)
  (setq-local syntax-propertize-function
              (lambda (start end) (put-text-property 2 3 'syntax-table (string-to-syntax "w"))))
  (mirimacs-syntax-check
   (and (not (forward-comment (- (point)))) (= (point) 4)
        (equal (get-text-property 2 'syntax-table) (string-to-syntax "w"))
        (= (skip-syntax-backward "w") -3)
        (= (skip-chars-forward "[:word:]") 1)
        (= (let ((parse-sexp-lookup-properties nil)) (skip-syntax-forward "w")) 0)
        (= (skip-syntax-forward "w") 2))
   'implicit-syntax-properties))

(with-temp-buffer
  (insert "λ!β!γ!δ!ε!ζ")
  (setq-local parse-sexp-lookup-properties t)
  (let ((table (make-syntax-table))
        (syntax-propertize-chunks 1)
        (syntax-propertize-extend-region-functions nil))
    (modify-syntax-entry ?! "w" table)
    (setq-local syntax-propertize-function
                (lambda (start end) (put-text-property start end 'syntax-table table)))
    (goto-char 1)
    (mirimacs-syntax-check
     (and (= (skip-syntax-forward "w") 11)
          (= (skip-syntax-backward "w") -11)
          (bobp))
     'syntax-property-table)))

(with-temp-buffer
  (insert "abc")
  (setq-local parse-sexp-lookup-properties t)
  (setq-local syntax-propertize-function (lambda (_start _end) (insert "!")))
  (mirimacs-syntax-check
   (condition-case nil (progn (skip-syntax-backward "w") nil) (error t))
   'reject-syntax-edit)
  (setq-local syntax-propertize-function nil)
  (goto-char 1)
  (mirimacs-syntax-check (not (zerop (skip-syntax-forward "^ "))) 'recover-syntax-edit))

(with-temp-buffer
  (insert "~##")
  (setq-local parse-sexp-lookup-properties t)
  (put-text-property 1 2 'syntax-table (string-to-syntax "/"))
  (put-text-property 2 3 'syntax-table (string-to-syntax "  p"))
  (put-text-property 3 4 'syntax-table (string-to-syntax "'"))
  (mirimacs-syntax-check
   (and (not (backward-prefix-chars)) (= (point) 3)
        (= (skip-syntax-forward "'") 1)
        (= (skip-syntax-backward "'") -1))
   'prefix-syntax-properties))
(with-temp-buffer
  (insert "a!b")
  (setq-local parse-sexp-lookup-properties t)
  (setq-local syntax-propertize-function
              (lambda (start end) (put-text-property 2 3 'syntax-table (string-to-syntax "w"))))
  (goto-char 2)
  (mirimacs-syntax-check
   (and (looking-at "!") (not (looking-at "[[:word:]]"))
        (not (get-text-property 2 'syntax-table))
        (looking-at "\\w") (looking-at "\\sw") (not (looking-at "\\b"))
        (equal (get-text-property 2 'syntax-table) (string-to-syntax "w"))
        (= (re-search-forward "\\w+") 4)
        (= (re-search-backward "\\<") 1))
   'regexp-syntax-properties))

(with-temp-buffer
  (insert "a!b x\\y")
  (setq-local parse-sexp-lookup-properties t)
  (setq-local syntax-propertize-function
              (lambda (start end) (put-text-property 2 3 'syntax-table (string-to-syntax "w"))))
  (set-syntax-table (make-syntax-table))
  (modify-syntax-entry ?\\ "\\")
  (goto-char 1)
  (mirimacs-syntax-check
   (and (forward-word) (= (point) 4)
        (let ((parse-sexp-lookup-properties nil)) (forward-word -1))
        (= (point) 3)
        (forward-word -1) (bobp)
        (forward-word 2) (= (point) 6)
        (backward-word) (= (point) 5)
        (let ((words-include-escapes t)) (forward-word))
        (eobp))
   'motion-syntax-properties))

'syntax-ok
