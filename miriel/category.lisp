;;;; Character categories for international/characters.el and buffer-local tables.
(in-package #:miriel)

(let ((script (el-intern "char-script-table")))
  (el-put script (el-intern "char-table-extra-slots") 1)
  (el-defvar script (el-make-char-table script)))

;; The 95 printable ASCII codes name categories. The category set is
;; indexed by character code, the documentation vector by code minus 32.
(defun el-check-category (code)
  (unless (typep code '(integer 32 126)) (el-wrong-type "categoryp" code))
  code)

(defun el-empty-category-set ()
  (make-array 128 :element-type 'bit :initial-element 0))

(defun el-check-category-set (set)
  (unless (and (bit-vector-p set) (= (length set) 128))
    (el-wrong-type "categorysetp" set))
  set)

(def-el "make-category-set" (categories)
  (unless (el-string-p categories) (el-wrong-type "stringp" categories))
  (when (and (stringp categories) (some (lambda (c) (> (char-code c) 127)) categories))
    (el-error "Multibyte string in make-category-set"))
  (let ((set (el-empty-category-set)))
    (loop for ch across (el-string categories)
          do (setf (aref set (el-check-category (char-code ch))) 1))
    set))

(def-el "category-set-mnemonics" (set)
  (el-check-category-set set)
  (with-output-to-string (out)
    (loop for code from 32 to 126 when (= 1 (aref set code))
          do (write-char (code-char code) out))))

(el-put (el-intern "category-table") (el-intern "char-table-extra-slots") 2)
(defun el-make-category-table ()
  (let ((table (el-make-char-table (el-intern "category-table"))))
    (setf (el-char-table-default table) (el-empty-category-set)
          (aref (el-char-extras table 1) 0) (make-array 95 :initial-element nil))
    table))

(defvar *el-standard-category-table* (el-make-category-table))
(el-defvar (el-intern "miriel--category-table") *el-standard-category-table*)
(el-make-variable-buffer-local (el-intern "miriel--category-table"))
(el-defvar (el-intern "word-combining-categories") nil)
(el-defvar (el-intern "word-separating-categories") nil)

(defun el-category-table-p (table)
  (and (el-char-table-p table) (eq (el-char-table-purpose table) (el-intern "category-table"))))

(defun el-check-category-table (table)
  (unless table (setq table (el-value (el-intern "miriel--category-table"))))
  (if (el-category-table-p table) table (el-wrong-type "category-table-p" table)))

(defun el-category-docs (table)
  ;; Both extra slots can be changed through the public char-table API.
  (let ((docs (aref (el-char-extras table 1) 0)))
    (unless (and (simple-vector-p docs) (= (length docs) 95))
      (el-signal "error" (list "Invalid category documentation vector" docs)))
    docs))

(el-primitives
 ("category-table-p" (object) el-category-table-p)
 ("make-category-table" () el-make-category-table))
(def-el "standard-category-table" () *el-standard-category-table*)
(def-el "category-table" () (el-check-category-table nil))
(def-el "set-category-table" (table)
  (el-set (el-intern "miriel--category-table") (el-check-category-table table)))
(def-el "char-category-set" (char)
  (values (el-char-ref (el-check-category-table nil) char)))

(def-el "copy-category-table" (&optional table)
  (let* ((source (el-check-category-table (or table *el-standard-category-table*)))
         (copy (el-copy-char-table source))
         (copies (make-hash-table :test 'eq)))
    ;; Unlike copy-sequence, detach the mutable category sets as well.
    (flet ((clone (set)
             (when set
               (or (gethash set copies)
                   (setf (gethash set copies) (copy-seq (el-check-category-set set)))))))
      (setf (el-char-table-extras copy) (vector (copy-seq (el-category-docs source)) nil)
            (el-char-table-default copy) (clone (el-char-table-default source))
            (el-char-table-ranges copy)
            (loop for (lo hi set) in (el-char-table-ranges source)
                  collect (list lo hi (clone set))))
      (maphash (lambda (index set) (setf (gethash index (el-char-table-entries copy)) (clone set)))
               (el-char-table-entries source)))
    copy))

(def-el "define-category" (category docstring &optional table)
  (el-check-category category)
  (unless (el-string-p docstring) (el-wrong-type "stringp" docstring))
  (let ((docs (el-category-docs (el-check-category-table table))) (index (- category 32)))
    (when (aref docs index) (el-error "Category ~C is already defined" (code-char category)))
    (setf (aref docs index) docstring))
  nil)

(def-el "category-docstring" (category &optional table)
  (el-check-category category)
  (aref (el-category-docs (el-check-category-table table)) (- category 32)))

(def-el "get-unused-category" (&optional table)
  (let ((docs (el-category-docs (el-check-category-table table))))
    (loop for code from 32 to 126 unless (aref docs (- code 32)) return code)))

(defun el-change-category-set (table set category value)
  ;; Copy on change. Many disjoint runs use the same few sets. Intern
  ;; them per table, keeping the hash keys separate from mutable results.
  (unless (= (aref (el-check-category-set set) category) value)
    (let* ((slots (el-char-table-extras table))
           (pool (or (aref slots 1) (setf (aref slots 1) (make-hash-table :test 'equal))))
           (key (copy-seq set)))
      (unless (and (hash-table-p pool) (eq (hash-table-test pool) 'equal))
        (el-signal "error" (list "Invalid category set table" pool)))
      (setf (aref key category) value)
      (let ((old (gethash key pool)))
        (if (equal old key) old (setf (gethash key pool) (copy-seq key)))))))

(def-el "modify-category-entry" (character category &optional table reset)
  (unless (or (integerp character) (consp character)) (el-wrong-type "consp" character))
  (let ((start (el-check-char-code (if (consp character) (car character) character)))
        (end (el-check-char-code (if (consp character) (cdr character) character)))
        (value (if reset 0 1)))
    (el-check-category category)
    (setq table (el-check-category-table table))
    (unless (aref (el-category-docs table) (- category 32))
      (el-error "Undefined category: ~C" (code-char category)))
    (if (el-short-char-range-p start end)
        ;; Charset maps supply many small runs. Do not scan the whole
        ;; table for each one, or copy a shared set for every character.
        (let (previous next)
          (loop for i from start to end for set = (el-char-ref table i) do
            (unless (and previous (eq previous set))
              (setq previous set next (el-change-category-set table set category value)))
            (when next (el-char-set table i next))))
        (loop for (lo hi set) in (el-char-spans table start end)
              for next = (el-change-category-set table set category value)
              when next do (el-set-char-range table (cons lo (1- hi)) next))))
  nil)
