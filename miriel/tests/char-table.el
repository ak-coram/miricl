;;; Character tables and inheritance.  -*- lexical-binding: t; -*-

(defun miriel-char-table-check (ok name)
  (unless ok (error "Character table test failed for %s" name)))

(let ((type (make-symbol "large-display-table")))
  (put type 'char-table-extra-slots -1)
  (miriel-char-table-check
   (condition-case nil (progn (make-char-table type) nil) (wrong-type-argument t))
   'negative-extra-slots)
  (put type 'char-table-extra-slots 18)
  (let ((table (make-char-table type)))
    (set-char-table-extra-slot table 17 'last)
    (miriel-char-table-check (eq (char-table-extra-slot table 17) 'last) 'display-extra-slots)))

(let ((parent (make-char-table nil)) (table (make-char-table 'case-table)))
  (miriel-char-table-check
   (and (char-table-p table) (arrayp table) (sequencep table) (not (vectorp table))
        (eq (type-of table) 'char-table) (= (length table) (1+ (max-char)))
        (= (max-char t) #x10ffff) (eq (char-table-subtype table) 'case-table)) 'type)
  (set-char-table-range parent '(128 . 256) 'inherited)
  (set-char-table-parent table parent)
  (set-char-table-range table '(129 . 255) 'child)
  (aset table 200 nil)
  (miriel-char-table-check
   (equal (mapcar (lambda (c) (aref table c)) '(127 128 129 200 255 256 257))
          '(nil inherited child inherited child inherited nil)) 'parent)
  (miriel-char-table-check
   (and (condition-case nil (progn (set-char-table-parent parent table) nil) (error t))
        (not (char-table-parent parent))) 'cycle)
  (set-char-table-range table (cons #x10001 (max-char)) 'wide)
  (aset table #x1ffff 'override)
  (set-char-table-range table '(#x1fffe . #x20000) 'middle)
  (miriel-char-table-check
   (and (not (aref table #x10000)) (eq (aref table #x10001) 'wide)
        (eq (aref table #x1ffff) 'middle) (eq (aref table #x20001) 'wide)
        (eq (aref table (max-char)) 'wide)) 'range)
  (set-char-table-extra-slot table 0 parent)
  (let ((copy (copy-sequence table)))
    (aset copy #x1ffff nil)
    (set-char-table-extra-slot copy 0 'detached)
    (miriel-char-table-check
     (and (eq (aref table #x1ffff) 'middle) (not (aref copy #x1ffff))
          (eq (char-table-extra-slot table 0) parent)
          (eq (char-table-parent copy) parent)) 'copy))
  (miriel-char-table-check
   (condition-case nil (progn (char-table-extra-slot table 3) nil)
     (args-out-of-range t)) 'bad-slot)
  (set-char-table-range table nil 'default)
  (miriel-char-table-check
   (and (eq (char-table-range table nil) 'default)
        (eq (aref table 200) 'default)) 'default))

(let ((table (make-char-table nil)) spans)
  (set-char-table-range table '(10 . 15) 'one)
  (set-char-table-range table '(14 . 17) 'two)
  (aset table 13 'two)
  (aset table 16 nil)
  (map-char-table (lambda (key value)
                    (let ((range (if (consp key) (cons (car key) (cdr key)) key)))
                      (setq spans (cons (list range value) spans)))) table)
  (miriel-char-table-check
   (equal spans '((17 two) ((13 . 15) two) ((10 . 12) one))) 'map-ranges))

'char-table-ok
