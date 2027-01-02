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
  (miriel-char-table-check
   (equal (mapcar #'vector-or-char-table-p
                  (list table [a] "a" (make-bool-vector 1 t) '(a)))
          '(t t nil nil nil))
   'vector-or-char-table)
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
  (dolist (index (list 'bad (1+ most-positive-fixnum) -1 (1+ (max-char))))
    (miriel-char-table-check
     (and (condition-case err (progn (aref table index) nil)
            (wrong-type-argument
             (equal err (list 'wrong-type-argument (if (fixnump index) 'characterp 'fixnump) index))))
          (eq (aref table (max-char)) 'wide))
     'invalid-index))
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
        (eq (aref table 200) 'default)) 'default)
  (let ((value (list 'new)))
    (miriel-char-table-check
     (and (eq (fillarray table value) table)
          (eq (char-table-range table nil) value)
          (eq (aref table 200) value) (eq (aref table #x1ffff) value)
          (eq (aref table (max-char)) value)
          (eq (char-table-extra-slot table 0) parent)
          (eq (char-table-parent table) parent)
          (eq (fillarray table nil) table)
          (null (char-table-range table nil)) (not (aref table #x1ffff))
          (eq (aref table 200) 'inherited)) 'fill)))

(let ((outer (make-char-table nil)) (middle (make-char-table nil))
      (inner (make-char-table nil)) (value (list 'inherited)))
  (set-char-table-parent inner middle)
  (set-char-table-parent middle outer)
  (aset outer 1001 value)
  (set-char-table-range middle '(1000 . 1999) 'range)
  (aset middle 1001 nil)
  (miriel-char-table-check
   (and (eq (aref inner 1000) 'range)
        (eq (aref inner 1001) value)
        (eq (char-table-range inner 1001) value)
        (eq (aref inner 1002) 'range)) 'inherited-range)
  (set-char-table-range middle nil 'fallback)
  (miriel-char-table-check (eq (aref inner 1001) 'fallback) 'inherited-default))

(let ((items (list 'a 'b)))
  (miriel-char-table-check
   (and (condition-case err (progn (fillarray items t) nil)
          (wrong-type-argument (eq (cadr err) 'arrayp)))
        (equal items '(a b))
        (equal (fillarray (vector 1 2) 'new) [new new])) 'array-only))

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

(let ((text "THE 77TH-hAtTED cat") (case-symbols-as-words nil))
  (miriel-char-table-check
   (and (equal (capitalize text) "The 77th-Hatted Cat")
        (equal (upcase-initials text) "THE 77TH-HAtTED Cat")
        (equal text "THE 77TH-hAtTED cat")
        (not (eq text (upcase-initials text)))
        (equal (capitalize "Aa_bb Cc_dd") "Aa_Bb Cc_Dd")
        (let ((case-symbols-as-words t))
          (equal (capitalize "Aa_bb Cc_dd") "Aa_bb Cc_dd"))
        (= (upcase-initials ?a) ?A)
        (= (upcase #x8000061) #x8000041)
        (= (upcase #x10000061) #x10000061)
        (condition-case err (progn (capitalize -1) nil)
          (wrong-type-argument (eq (cadr err) 'char-or-string-p))))
   'case-conversion)
  (let ((old (syntax-table)) (new (copy-syntax-table)))
    (unwind-protect
        (progn
          (modify-syntax-entry ?- "w" new)
          (set-syntax-table new)
          (miriel-char-table-check
           (and (equal (capitalize text) "The 77th-hatted Cat")
                (equal (upcase-initials text) "THE 77TH-hAtTED Cat"))
           'word-syntax))
      (set-syntax-table old))))

(let ((old (current-case-table)) (new (make-char-table 'case-table)))
  (unwind-protect
      (progn
        (aset new ?X ?q)
        (aset new ?q ?q)
        (set-case-table new)
        (miriel-char-table-check
         (and (= (upcase ?q) ?X) (equal (downcase "XAB") "qAB")
              (equal (upcase "qab") "Xab") (equal (capitalize "qXX") "Qqq"))
         'current-case-table))
    (set-case-table old)))

(let ((a (make-char-table nil)) (b (make-char-table nil)))
  (aset a ?a '(1)) (aset a ?z a)
  (aset b ?z b) (aset b ?a '(1))
  (unless (and (equal a b) (equal a (copy-sequence a))
               (= (sxhash-equal a) (sxhash-equal b)))
    (error "Character table comparison"))
  (aset b ?a '(2))
  (when (equal a b) (error "Ignored character table changes")))

'char-table-ok
