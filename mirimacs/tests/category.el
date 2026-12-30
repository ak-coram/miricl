;;; Category table contracts shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-category-check (ok name)
  (if (not ok) (error "Category test failed: %s" name)))

(let ((set (make-category-set "z aaz~")))
  (mirimacs-category-check
   (and (bool-vector-p set) (eq (type-of set) 'bool-vector)
        (arrayp set) (sequencep set) (not (vectorp set)) (= (length set) 128)
        (equal (category-set-mnemonics set) " az~")
        (equal set (make-category-set " az~"))
        (not (aref set ?A)) (eq (aset set ?A 'yes) 'yes) (eq (aref set ?A) t)
        (equal (category-set-mnemonics set) " Aaz~")
        (condition-case nil (progn (make-category-set "a\t") nil) (wrong-type-argument t))
        (condition-case nil (progn (make-category-set "界") nil) (error t))
        (condition-case nil (progn (category-set-mnemonics (make-vector 128 nil)) nil)
          (wrong-type-argument t))) 'sets))

(let ((table (make-category-table)))
  (define-category ?x "Example" table)
  (modify-category-entry ?a ?x table)
  (aset (aref table ?a) ?x nil)
  (modify-category-entry ?b ?x table)
  (mirimacs-category-check
   (and (not (aref (aref table ?a) ?x)) (aref (aref table ?b) ?x)) 'edited-set))

(with-temp-buffer
  (let* ((standard (standard-category-table))
         (table (make-category-table))
         (unused (get-unused-category standard)))
    (mirimacs-category-check
     (and (eq (category-table) standard) (category-table-p table)
          (char-table-p table) (eq (char-table-subtype table) 'category-table)
          (not (category-table-p (make-char-table nil)))
          (not (category-docstring ?C table))
          (not (define-category ?C "Han" table))
          (eq (set-category-table table) table)
          (not (define-category ?j "Japanese"))
          (equal (category-docstring ?C) "Han")
          (equal (category-set-mnemonics (char-category-set ?界)) "")
          (with-temp-buffer (eq (category-table) standard))
          (eq (category-table) table)) 'buffer)
    (define-category unused "Local")
    (mirimacs-category-check
     (and (not (category-docstring unused (copy-category-table)))
          (equal (category-docstring unused (copy-category-table table)) "Local")) 'default)
    ;; Apply a wide change across existing short ranges, then reset part
    ;; of a run. Keep both sides of each boundary and unrelated memberships.
    (modify-category-entry '(#x4e00 . #x4e02) ?j)
    (modify-category-entry '(#x3400 . #x9fff) ?C table)
    (let ((old (char-category-set #x4e01)))
      (mirimacs-category-check
       (and (eq old (aref table #x4e01))
            (not (modify-category-entry '(#x4e01 . #x5000) ?C nil t))
            (equal (category-set-mnemonics old) "Cj")
            (equal (mapcar (lambda (c) (category-set-mnemonics (char-category-set c)))
                           '(#x33ff #x3400 #x4e00 #x4e01 #x4e02 #x4e03 #x5000 #x5001 #x9fff #xa000))
                   '("" "C" "Cj" "j" "j" "" "" "C" "C" ""))) 'overlap))
    (let ((copy (copy-category-table table)))
      (aset (aref copy #x4e00) ?j nil)
      (modify-category-entry (max-char) ?C copy)
      (mirimacs-category-check
       (and (not (aref (aref copy #x4e00) ?j))
            (aref (char-category-set #x4e00) ?j)
            (aref (aref copy (max-char)) ?C)
            (not (aref (char-category-set (max-char)) ?C))) 'copy))
    (mirimacs-category-check
     (and (condition-case nil (define-category ?C "Duplicate") (error t))
          (condition-case nil (define-category 31 "Bad") (wrong-type-argument t))
          (condition-case nil (define-category 127 "Bad") (wrong-type-argument t))
          (condition-case nil (modify-category-entry ?a (get-unused-category)) (error t))
          (condition-case nil (modify-category-entry '(97 . -1) ?C) (wrong-type-argument t))
          (condition-case nil (progn (set-category-table 1) nil) (wrong-type-argument t))
          (condition-case nil (progn (copy-category-table (make-char-table nil)) nil)
            (wrong-type-argument t))
          (eq (category-table) table) (equal (category-docstring ?C) "Han")
          (not (modify-category-entry ?a ?C)) (aref (char-category-set ?a) ?C)) 'recovery)))

(let ((table (make-category-table)) (code 32))
  (while (<= code 126)
    (define-category code "Used" table)
    (setq code (1+ code)))
  (mirimacs-category-check (not (get-unused-category table)) 'full))

'category-ok
