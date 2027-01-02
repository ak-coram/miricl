;;;; Sparse Emacs character tables, independent of buffers and display.
(in-package #:miriel)

;; Keep individual assignments cheap for keymaps. A wide interval, such as
;; all non-ASCII self-inserting characters, occupies a single range.
(defstruct el-char-table purpose default parent extras
  (entries (make-hash-table :test 'eql)) ranges)
(setf (gethash 'el-char-table *el-struct-types*) (el-intern "char-table"))
(setf (gethash 'el-char-table *el-equal-components*)
      (lambda (table)
        ;; Entries and disjoint intervals can be assigned in any order.
        (list (el-char-table-purpose table) (el-char-table-default table)
              (el-char-table-parent table) (el-char-table-extras table)
              (sort (copy-list (el-char-table-ranges table)) #'< :key #'car)
              (sort (loop for index being the hash-keys of (el-char-table-entries table)
                          using (hash-value value) collect (cons index value))
                    #'< :key #'car))))


(defun el-check-char-table (table)
  (if (el-char-table-p table) table (el-wrong-type "char-table-p" table)))

(defun el-make-char-table (purpose &optional init)
  (let ((n (or (el-get purpose (el-intern "char-table-extra-slots")) 0)))
    ;; GNU Emacs 31.1 checks a nonnegative fixnum. disp-table.el
    ;; already uses more slots than the limit in the manual.
    (unless (and (typep n 'fixnum) (>= n 0)) (el-wrong-type "natnump" n))
    (make-el-char-table :purpose purpose :default init
                        :extras (make-array n :initial-element init)
                        :ranges (when init (list (list 0 #x3fffff init))))))

(defun el-copy-char-table (table)
  (let ((copy (make-el-char-table :purpose (el-char-table-purpose table)
                                  :default (el-char-table-default table)
                                  :parent (el-char-table-parent table)
                                  :extras (copy-seq (el-char-table-extras table))
                                  :ranges (el-char-table-ranges table))))
    ;; Ranges are immutable. Entries and extra slots are shallow copies.
    (maphash (lambda (k v) (setf (gethash k (el-char-table-entries copy)) v))
             (el-char-table-entries table))
    copy))

(defun el-char-ref (table index)
  (declare (inline el-check-char-code el-check-char-table))
  (el-check-char-code index)
  (let ((owner (el-check-char-table table)) explicit)
    (loop
      (multiple-value-bind (value found) (gethash index (el-char-table-entries owner))
        ;; Even a nil point masks a containing range.
        (unless found
          (dolist (span (el-char-table-ranges owner))
            (when (<= (first span) index (second span))
              (setq value (third span) found t)
              (return))))
        (let ((result (or value (el-char-table-default owner))))
          (when result (return (values result t))))
        ;; In a keymap only a local nil can shadow an inherited command.
        (when (eq owner table) (setq explicit found)))
      (unless (setq owner (el-char-table-parent owner))
        (return (values nil explicit))))))

(defun el-char-set (table index value)
  (el-check-char-code index)
  (setf (gethash index (el-char-table-entries (el-check-char-table table))) value))

(defun el-clear-char-range (table start end)
  (let ((entries (el-char-table-entries table)) ranges)
    (if (= start end) (remhash start entries)
        (maphash (lambda (key value)
                   (declare (ignore value))
                   (when (<= start key end) (remhash key entries)))
                 entries))
    (dolist (span (el-char-table-ranges table))
      (let ((a (first span)) (b (second span)) (value (third span)))
        (cond ((or (< b start) (> a end)) (push span ranges))
              (t (when (< a start) (push (list a (1- start) value) ranges))
                 (when (> b end) (push (list (1+ end) b value) ranges))))))
    (setf (el-char-table-ranges table) ranges)))

(defun el-char-remove (table index)
  (el-check-char-code index)
  (el-clear-char-range (el-check-char-table table) index index)
  nil)

(defun el-short-char-range-p (start end)
  ;; Handle up to one low byte's worth of adjacent indices as point
  ;; updates. This keeps the many short, disjoint runs from charset
  ;; mappings out of the range list and avoids rescanning it per run.
  (< (- end start) #x100))

(defun el-set-char-range (table range value)
  (el-check-char-table table)
  (cond ((null range) (setf (el-char-table-default table) value))
        ((or (eq range t) (consp range))
         (let ((a (if (eq range t) 0 (el-check-char-code (car range))))
               (b (if (eq range t) #x3fffff (el-check-char-code (cdr range)))))
           (cond ((el-short-char-range-p a b)
                  (loop for i from a to b do
                    (setf (gethash i (el-char-table-entries table)) value)))
                 (t
                  (el-clear-char-range table a b)
                  (push (list a b value) (el-char-table-ranges table))))))
        (t (el-char-set table range value)))
  value)

(defun el-char-spans (table start end)
  ;; Resolve only the places where the effective value can change. Include
  ;; the parent chain and finish collecting spans before running callbacks.
  (let ((points (list start (1+ end))) spans)
    (loop for t1 = (el-check-char-table table) then (el-char-table-parent t1)
          while t1 do
            (maphash (lambda (key value)
                       (declare (ignore value))
                       (when (<= start key end)
                         (push key points) (push (1+ key) points)))
                     (el-char-table-entries t1))
            (dolist (interval (el-char-table-ranges t1))
              (when (<= start (car interval) end) (push (car interval) points))
              (when (<= start (second interval) end) (push (1+ (second interval)) points))))
    (loop for (a b) on (sort points #'<) while b
          when (< a b) do
            (let ((value (el-char-ref table a)))
              (when value
                (if (and spans (= (second (car spans)) a) (el-eq value (third (car spans))))
                    (setf (second (car spans)) b)
                    (push (list a b value) spans)))))
    (nreverse spans)))

;; GNU chartab.c maps the decoded values of indexed Unicode properties.
;; aref and char-table-range still expose their raw indices.
(defun el-char-property-slots (table)
  (let ((slots (el-char-table-extras table)))
    (and (= (length slots) 5)
         (el-eq (el-char-table-purpose table) (el-intern-literal "char-code-property-table"))
         slots)))

(defun el-property-values (slots)
  (let ((values (aref slots 4)))
    (unless (and (vectorp values) (not (el-string-p values)) (not (bit-vector-p values)))
      (el-wrong-type "vectorp" values))
    values))

(defun el-unicode-value (slots value)
  (if (and (eql 0 (aref slots 1)) (typep value '(integer 0 *)))
      (let ((values (el-property-values slots)))
        (if (< value (length values)) (aref values value) value))
      value))

(defun el-map-char-table (function table)
  (let ((slots (el-char-property-slots (el-check-char-table table))))
    (loop for (a b v) in (el-char-spans table 0 #x3fffff)
          do (el-funcall function (if (= (1+ a) b) a (cons a (1- b)))
                         (if slots (el-unicode-value slots v) v))))
  nil)

(defun el-char-extras (table n)
  (let ((extras (el-char-table-extras (el-check-char-table table))))
    (el-array-check extras n)
    extras))

(el-primitives
 ("char-table-p" (object) el-char-table-p)
 ("make-char-table" (purpose &optional init) el-make-char-table)
 ("set-char-table-range" (char-table range value) el-set-char-range)
 ("map-char-table" (function char-table) el-map-char-table))
(def-el-direct "vector-or-char-table-p" (object)
  (or (el-vector-p object) (el-char-table-p object)))
(def-el "char-table-subtype" (table) (el-char-table-purpose (el-check-char-table table)))
(def-el "char-table-parent" (table) (el-char-table-parent (el-check-char-table table)))
(def-el "set-char-table-parent" (table parent)
  (el-check-char-table table)
  (when parent
    (loop for p = (el-check-char-table parent) then (el-char-table-parent p) while p
          when (eq p table) do (el-error "Circular character table parent")))
  (setf (el-char-table-parent table) parent))
(def-el "char-table-range" (table range)
  (cond ((null range) (el-char-table-default (el-check-char-table table)))
        ((consp range) (el-check-char-code (cdr range)) (el-char-ref table (car range)))
        (t (el-char-ref table range))))
(def-el-direct "char-table-extra-slot" (table n) (aref (el-char-extras table n) n))
(def-el "set-char-table-extra-slot" (table n value) (setf (aref (el-char-extras table n) n) value))

(def-el "optimize-char-table" (table &optional test)
  ;; Adjacent spans can share one value. Leave point overrides, defaults
  ;; and the parent chain intact, and keep copied tables independent.
  (let ((ranges (sort (copy-list (el-char-table-ranges (el-check-char-table table)))
                      #'< :key #'car))
        (compare (if test (el-function test) #'el-equal))
        result)
    (loop for (lo hi value) in ranges for last = (car result)
          do (if (and last (= lo (1+ (second last))) (funcall compare (third last) value))
                 (setf (second last) hi)
                 (push (list lo hi value) result)))
    (setf (el-char-table-ranges table) result))
  nil)

(el-put (el-intern "case-table") (el-intern "char-table-extra-slots") 3)
