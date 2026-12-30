;;; Character table and Mule contracts shared with GNU Emacs 31.1. -*- lexical-binding: t; -*-

(defun mirimacs-character-check (ok name)
  (if (not ok) (error "Character test failed: %s" name)))

(mirimacs-character-check
 (and (equal (mapcar #'unibyte-char-to-multibyte '(0 127 128 255)) '(0 127 #x3fff80 #x3fffff))
      (equal (mapcar #'multibyte-char-to-unibyte '(127 128 255 256 #x3fff7f #x3fff80 #x3fffff))
             '(127 128 255 -1 -1 128 255))
      (condition-case nil (progn (unibyte-char-to-multibyte 256) nil) (error t))
      (condition-case nil (progn (multibyte-char-to-unibyte -1) nil) (wrong-type-argument t)))
 'raw-bytes)

(let ((raw (string-to-multibyte (propertize "a\200\377" 'example t))))
  (mirimacs-character-check
   (and (multibyte-string-p (string-to-multibyte ""))
        (multibyte-string-p (string-to-multibyte "a"))
        (multibyte-string-p raw) (eq raw (string-to-multibyte raw))
        (not (get-text-property 0 'example raw))
        (equal (string-to-list raw) '(97 #x3fff80 #x3fffff)))
   'string-to-multibyte))

(let ((type (make-symbol "large-display-table")))
  (put type 'char-table-extra-slots -1)
  (mirimacs-character-check
   (condition-case nil (progn (make-char-table type) nil) (wrong-type-argument t))
   'negative-extra-slots)
  (put type 'char-table-extra-slots 18)
  (let ((table (make-char-table type)))
    (set-char-table-extra-slot table 17 'last)
    (mirimacs-character-check (eq (char-table-extra-slot table 17) 'last) 'display-extra-slots)))

(let ((parent (make-char-table nil)) (table (make-char-table 'case-table)))
  (mirimacs-character-check
   (and (char-table-p table) (arrayp table) (sequencep table) (not (vectorp table))
        (eq (type-of table) 'char-table) (= (length table) (1+ (max-char)))
        (= (max-char t) #x10ffff) (eq (char-table-subtype table) 'case-table)) 'type)
  (set-char-table-range parent '(128 . 256) 'inherited)
  (set-char-table-parent table parent)
  (set-char-table-range table '(129 . 255) 'child)
  (aset table 200 nil)
  (mirimacs-character-check
   (equal (mapcar (lambda (c) (aref table c)) '(127 128 129 200 255 256 257))
          '(nil inherited child inherited child inherited nil)) 'parent)
  (mirimacs-character-check
   (and (condition-case nil (progn (set-char-table-parent parent table) nil) (error t))
        (not (char-table-parent parent))) 'cycle)
  (set-char-table-range table (cons #x10001 (max-char)) 'wide)
  (aset table #x1ffff 'override)
  (set-char-table-range table '(#x1fffe . #x20000) 'middle)
  (mirimacs-character-check
   (and (not (aref table #x10000)) (eq (aref table #x10001) 'wide)
        (eq (aref table #x1ffff) 'middle) (eq (aref table #x20001) 'wide)
        (eq (aref table (max-char)) 'wide)) 'range)
  (set-char-table-extra-slot table 0 parent)
  (let ((copy (copy-sequence table)))
    (aset copy #x1ffff nil)
    (set-char-table-extra-slot copy 0 'detached)
    (mirimacs-character-check
     (and (eq (aref table #x1ffff) 'middle) (not (aref copy #x1ffff))
          (eq (char-table-extra-slot table 0) parent)
          (eq (char-table-parent copy) parent)) 'copy))
  (mirimacs-character-check
   (condition-case nil (progn (char-table-extra-slot table 3) nil)
     (args-out-of-range t)) 'bad-slot)
  (set-char-table-range table nil 'default)
  (mirimacs-character-check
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
  (mirimacs-character-check
   (equal spans '((17 two) ((13 . 15) two) ((10 . 12) one))) 'map-ranges))

(mirimacs-character-check
 (and (case-table-p (standard-case-table)) (case-table-p ascii-case-table)
      (= (aref ascii-case-table ?A) ?a)
      (= (aref (char-table-extra-slot ascii-case-table 0) ?a) ?A)
      (not (char-table-extra-slot ascii-case-table 2))
      (= (aref (char-table-extra-slot (standard-case-table) 2) ?A) ?a)) 'ascii)

(mirimacs-character-check
 (and (charsetp 'ascii) (charsetp 'iso-8859-1) (charsetp 'unicode)
      (charsetp 'chinese-gb2312) (charsetp 'cp850)
      (eq (charset-plist 'cp850) (charset-plist 'ibm850))
      (= (charset-dimension 'unicode) 3)
      (= (decode-char 'eight-bit 255) (max-char))
      (= (decode-char 'gb18030-4-byte-smp '(#x9030 . #x8130)) #x10000)
      (= (encode-char #x10000 'gb18030-4-byte-smp) #x90308130)
      (not (decode-char 'ascii 128)) (not (encode-char ?界 'ascii))
      (condition-case nil (progn (decode-char 'ascii 0.5) nil) (error t))) 'charsets)

(let ((priority (charset-priority-list)))
  (unwind-protect
      (progn
        (set-charset-priority 'unicode)
        (with-temp-buffer
          (insert "aé😀")
          (goto-char 2)
          (mirimacs-character-check
           (and (equal (mapcar #'charset-after '(0 1 nil 3 4 5)) '(nil ascii unicode unicode nil nil))
                (eq (char-charset #x3fffff) 'eight-bit)
                (eq (char-charset ?a 'utf-8) 'unicode)
                (eq (char-charset ?é '(iso-8859-1 unicode)) 'iso-8859-1)
                (null (char-charset ?λ '(iso-8859-1))))
           'charset-after))
        (set-charset-priority 'iso-8859-1 'unicode 'iso-8859-1)
        (mirimacs-character-check
         (and (eq (charset-priority-list t) 'iso-8859-1)
              (eq (char-charset ?é) 'iso-8859-1)
              (eq (nth 1 (charset-priority-list)) 'unicode)
              (= (length priority) (length (charset-priority-list)))
              (condition-case nil
                  (progn (set-charset-priority 'ascii 'mirimacs-absent) nil)
                (error t))
              (eq (charset-priority-list t) 'iso-8859-1)) 'priority))
    (apply #'set-charset-priority priority)))

(let ((parents (list 'ascii)))
  (setcdr parents parents)
  ;; A higher-priority mapping leaves the unused parents untouched.
  (define-charset 'mirimacs-grid "Offset mapping."
    :code-space [0 1] :code-offset ?A :map [0 ?Z] :superset parents)
  (mirimacs-character-check
   (and (= (decode-char 'mirimacs-grid 0) ?A)
        (condition-case nil
            (progn (define-charset 'mirimacs-grid "Circular parents."
                     :code-space [0 1] :superset parents)
                   nil)
          (circular-list t))
        (= (decode-char 'mirimacs-grid 1) ?B))
   'charset-parent-cycle))

(define-charset 'mirimacs-grid "Sparse two-byte grid."
  :code-space [33 36 33 126] :code-offset #x28083a)
(mirimacs-character-check
 (and (= (decode-char 'mirimacs-grid #x2221) #x28083e)
      (= (encode-char #x28083e 'mirimacs-grid) #x2221)
      (not (decode-char 'mirimacs-grid #x2125))) 'offset)

(mirimacs-character-check
 (and (coding-system-p nil) (coding-system-p 'utf-8) (coding-system-p 'latin-1-mac)
      (not (coding-system-p 'mirimacs-absent))
      (condition-case nil (check-coding-system 'mirimacs-absent) (coding-system-error t))
      (eq (coding-system-base nil) 'no-conversion)
      (eq (coding-system-base 'latin-1-dos) 'iso-latin-1)
      (eq (coding-system-category 'utf-8) 'coding-category-utf-8)
      (not (coding-system-get 'utf-7 :ascii-compatible-p))
      (coding-system-equal 'binary 'no-conversion)
      (equal (coding-system-eol-type 'cp65001) [utf-8-unix utf-8-dos utf-8-mac])
      (equal (mapcar #'coding-system-eol-type '(utf-8-unix utf-8-dos utf-8-mac)) '(0 1 2))
      (memq 'latin-1-unix (coding-system-aliases 'iso-latin-1-unix))
      (eq (coding-system-priority-list t) (car (coding-system-priority-list))))
 'coding-systems)

(define-charset 'mirimacs-mapped "Disjoint ranges and duplicate mappings."
  :code-space [1 10] :map [1 90 2 65 3 66 5 66 6 68])
(define-charset 'mirimacs-part "Subset." :code-space [22 26]
  :subset '(mirimacs-mapped 2 6 20))
(define-charset 'mirimacs-combined "Superset." :code-space [1 36]
  :superset '(mirimacs-mapped (mirimacs-part . 10)))
(let (all partial)
  (map-charset-chars (lambda (key arg) (push (list (car key) (cdr key) arg) all))
                     'mirimacs-mapped 'extra)
  (map-charset-chars (lambda (key arg) (push (list (car key) (cdr key) arg) partial))
                     'mirimacs-part nil 22 25)
  (mirimacs-character-check
   (and (equal all '((90 90 extra) (68 68 extra) (65 66 extra)))
        (equal partial '((65 66 nil)))
        (not (decode-char 'mirimacs-mapped 4))
        (= (encode-char 66 'mirimacs-mapped) 3)
        (= (encode-char 66 'mirimacs-part) 23)
        (= (decode-char 'mirimacs-combined 35) 66)
        (condition-case nil (progn (map-charset-chars #'ignore 'ascii nil -2) nil)
          (wrong-type-argument t))
        (= (decode-char 'mirimacs-mapped 6) 68)) 'map))

'characters-ok
