;;;; Case selection and equivalence classes for Emacs Lisp.
(in-package #:miriel)

;;; The bootstrap case table is ASCII. mule.el copies it before language
;;; environments can install their own character mappings.
(defun el-ascii-case-table ()
  (let* ((purpose (el-intern "case-table"))
         (down (el-make-char-table purpose))
         (up (el-make-char-table purpose))
         (equiv (el-make-char-table purpose)))
    (dotimes (c 128)
      (let ((lower (if (<= 65 c 90) (+ c 32) c))
            (upper (if (<= 97 c 122) (- c 32) c)))
        (el-char-set down c lower)
        (el-char-set up c upper)
        (el-char-set equiv c (if (= c upper) lower upper))))
    (let ((canon (el-copy-char-table down)))
      (setf (aref (el-char-table-extras canon) 2) equiv
            (el-char-table-extras down) (vector up canon equiv)))
    down))

(defun el-case-table-p (object)
  (and (el-char-table-p object) (eq (el-char-table-purpose object) (el-intern "case-table"))
       (let ((slots (el-char-table-extras object)))
         (and (>= (length slots) 3)
              (or (null (aref slots 0)) (el-char-table-p (aref slots 0)))
              (or (and (null (aref slots 1)) (null (aref slots 2)))
                  (and (el-char-table-p (aref slots 1))
                       (or (null (aref slots 2)) (el-char-table-p (aref slots 2)))))))))

;; Mirror casetab.c. First build an identity map over the source domain,
;; then splice each code into its representative's cycle in increasing
;; order. This also supplies the inverse for one-to-one case pairs.
(defun el-case-permutation (spans)
  (let ((table (el-make-char-table (el-intern "case-table"))))
    (loop for (start end value) in spans when (typep value '(integer 0 *)) do
      (el-check-char-code value)
      (loop for code from start below end do (el-char-set table code code)))
    (loop for (start end value) in spans when (typep value '(integer 0 *)) do
      (loop for code from start below end for old = (el-char-ref table value) do
        (el-char-set table value code)
        (el-char-set table code old)))
    table))

;; Buffer selection snapshots all four tables. case-table.el clears the
;; derived slots while editing a table to force derivation on reselection.
(defstruct el-cases down up canon eqv)

(defun el-prepare-cases (down)
  (unless (el-case-table-p down) (el-wrong-type "case-table-p" down))
  (let* ((extras (el-char-table-extras down))
         (spans (and (not (and (aref extras 0) (aref extras 1)))
                     (el-char-spans down 0 #x3fffff)))
         (up (or (aref extras 0) (el-case-permutation spans)))
         (canon (or (aref extras 1)
                    (let ((table (el-make-char-table (el-intern "case-table"))))
                      (loop for (a b v) in spans when (typep v '(integer 0 *)) do
                        (let ((upper (el-char-ref up v)))
                          (el-set-char-range table (cons a (1- b))
                                             (el-char-ref down upper))))
                      table)))
         (eqv (or (aref extras 2)
                  (el-case-permutation (el-char-spans canon 0 #x3fffff)))))
    (when (> (length (el-char-table-extras canon)) 2)
      (setf (aref (el-char-table-extras canon) 2) eqv))
    (setf (aref extras 0) up (aref extras 1) canon (aref extras 2) eqv)
    (make-el-cases :down down :up up :canon canon :eqv eqv)))

(defvar *el-bootstrap-case-table* (el-ascii-case-table))
(defvar *el-standard-cases* (el-prepare-cases *el-bootstrap-case-table*))

(defun el-default-cases ()
  ;; case-table.el invalidates derived slots when it changes the default
  ;; table. Rebuild them on buffer initialization without disturbing
  ;; the case mappings already selected in other buffers.
  (let* ((cases *el-standard-cases*)
         (down (el-cases-down cases))
         (slots (el-char-table-extras down)))
    (if (and (eq (aref slots 0) (el-cases-up cases))
             (eq (aref slots 1) (el-cases-canon cases))
             (eq (aref slots 2) (el-cases-eqv cases)))
        cases
        (setq *el-standard-cases* (el-prepare-cases down)))))

;; A standalone VM has a single current table. An editor selects a
;; snapshot on each buffer and supplies its own accessor.
(defvar *el-selected-cases* *el-standard-cases*)
(defvar *el-buffer-cases* nil)
(defun el-current-cases ()
  (if *el-buffer-cases* (funcall *el-buffer-cases* nil) *el-selected-cases*))

(el-primitives ("case-table-p" (object) el-case-table-p))
(def-el "standard-case-table" () (el-cases-down *el-standard-cases*))
(def-el "current-case-table" () (el-cases-down (el-current-cases)))
(def-el "set-case-table" (table)
  (let ((cases (el-prepare-cases table)))
    (if *el-buffer-cases* (funcall *el-buffer-cases* cases) (setq *el-selected-cases* cases)))
  table)
(def-el "set-standard-case-table" (table)
  (setf *el-standard-cases* (el-prepare-cases table))
  table)

(defun el-case-code (table code)
  (let ((value (el-char-ref table code)))
    (if value (el-check-char-code value) code)))

(defun el-case-fold-code (code cases)
  (cond ((null cases) code)
        ((and (eq (el-cases-down cases) *el-bootstrap-case-table*) (>= code 128)
              (not (el-char-ref (el-cases-canon cases) code)))
         (el-search-code code t))
        (t (el-case-code (el-cases-canon cases) code))))

(defun el-case-class (code)
  (let* ((cases (el-current-cases)) (down (el-cases-down cases)))
    (cond ((and (eq down *el-bootstrap-case-table*) (<= 128 code #x10ffff)
                (not (el-char-ref down code)))
           (let ((ch (code-char code)))
             (cond ((upper-case-p ch) :upper) ((lower-case-p ch) :lower))))
          ((/= code (el-case-code down code)) :upper)
          ((/= code (el-case-code (el-cases-up cases) code)) :lower))))

(defun el-case-in-range (code lo hi cases)
  (or (<= lo code hi)
      (and cases (<= lo (el-case-fold-code code cases) hi))
      (and cases
           (if (and (eq (el-cases-down cases) *el-bootstrap-case-table*)
                    (<= 128 code #x10ffff) (not (el-char-ref (el-cases-eqv cases) code)))
               (<= lo (char-code (char-upcase (code-char code))) hi)
               ;; A user-supplied permutation can be malformed. Detect
               ;; cycles that never return to CODE without a size limit.
               (let ((eqv (el-cases-eqv cases)) (slow code) (step nil))
                 (loop for c = (el-char-ref eqv code) then (el-char-ref eqv c)
                       while (and c (/= (el-check-char-code c) code))
                       when (<= lo c hi) return t
                       do (when step (setq slow (el-char-ref eqv slow)))
                          (setq step (not step))
                          (when (eql c slow) (el-error "Malformed case equivalences for ~S" code))))))))
