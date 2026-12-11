(in-package :cl-user)

(defparameter *file-reference-order* (list (fboundp 'file-reference-projected)))
(defmacro file-reference-element (pair) (list 'car pair))
(defun file-reference-projected (pair) (file-reference-element pair))
(defun file-reference-primary (pair expected) (eq (file-reference-projected pair) expected))
(defmacro file-reference-element (pair) (list 'cdr pair))
(push (fboundp 'file-reference-projected) *file-reference-order*)

(defun file-reference-local (pair) (car pair))
(defun file-reference-out-of-line (pair expected)
  (declare (notinline file-reference-local))
  (eq (file-reference-local pair) expected))
(defun file-reference-dynamic (pair) (funcall (fdefinition 'file-reference-local) pair))
(defun file-reference-proclaimed (pair) (car pair))
(declaim (notinline file-reference-proclaimed))
(defun file-reference-after-proclamation (pair expected) (eq (file-reference-proclaimed pair) expected))
(defun file-reference-cross-file (pair expected) (eq (file-reference-external pair) expected))
(defun file-reference-shadow (pair)
  (flet ((file-reference-projected (x) (cdr x))) (file-reference-projected pair)))

(defun check-file-reference-fresh-calls (pair)
  ;; Each reader label shares one fresh symbol across its definition and use.
  (macrolet ((element (x) (list 'car x)))
    (symbol-macrolet ((item (element pair)))
      (flet ((#1=#:local (x) (values x :flet)))
        (labels ((#2=#:walk (x) (if (consp x) (#2# (element x)) x)))
          (unwind-protect
               (progn
                 (setf (fdefinition '#3=#:later) #'list)
                 (equal (#3# (multiple-value-list (#1# item)) (#2# (element pair)))
                        (list (list (car pair) :flet) (caar pair))))
            (fmakunbound '#3#)))))))

(defun file-reference-packed-step (words)
  (declare (type (simple-array (unsigned-byte 32) (4)) words))
  (setf (aref words 3)
        (file-reference-word-add
          (file-reference-word-add (aref words 0) (aref words 1))
          (aref words 2)))
  (values))

(defun file-reference-word-values (left right)
  (declare (notinline file-reference-word-add))
  (file-reference-word-add left right))

(defun check-file-reference-packed-words ()
  (let ((words (make-array 4 :element-type '(unsigned-byte 32)
                            :initial-contents '(#xffffffff 2 #x80000000 0)))
        (original (fdefinition 'file-reference-word-add))
        (calls 0))
    (and (null (multiple-value-list (file-reference-packed-step words)))
         (= (aref words 3) #x80000001)
         (unwind-protect
              (progn
                (setf (fdefinition 'file-reference-word-add)
                      (lambda (left right)
                        (incf calls)
                        (values (ldb (byte 32 0) (+ left right 4)) :live)))
                (and (null (multiple-value-list (file-reference-packed-step words)))
                     (= calls 2)
                     (= (aref words 3) #x80000009)
                     (equal (multiple-value-list (file-reference-word-values #xffffffff 2))
                            '(5 :live))))
           (setf (fdefinition 'file-reference-word-add) original))
         (progn (file-reference-packed-step words) (= (aref words 3) #x80000001)))))

(defun check-file-reference-bindings ()
  (let* ((a (list :a)) (b (list :b)) (pair (cons a b))
         (local (fdefinition 'file-reference-local)) (external (fdefinition 'file-reference-external))
         (proclaimed (fdefinition 'file-reference-proclaimed))
         (replacement (lambda (x) (values (cdr x) :second))))
    (and (equal *file-reference-order* '(t nil))
         (equal (multiple-value-list (file-reference-primary pair a)) '(t))
         (equal (multiple-value-list (file-reference-primary pair b)) '(nil))
         (eq (file-reference-shadow pair) b)
         (check-file-reference-fresh-calls pair)
         (check-file-reference-packed-words)
         (unwind-protect
              (progn
                (setf (fdefinition 'file-reference-local) replacement
                      (fdefinition 'file-reference-proclaimed) replacement
                      (fdefinition 'file-reference-external) replacement)
                (and (equal (multiple-value-list (file-reference-out-of-line pair b)) '(t))
                     (equal (multiple-value-list (file-reference-after-proclamation pair b)) '(t))
                     (equal (multiple-value-list (file-reference-cross-file pair b)) '(t))
                     (equal (multiple-value-list (file-reference-dynamic pair)) (list b :second))))
           (setf (fdefinition 'file-reference-local) local
                 (fdefinition 'file-reference-proclaimed) proclaimed
                 (fdefinition 'file-reference-external) external)))))
