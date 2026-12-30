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

'syntax-ok
