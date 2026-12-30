;;; Structures with typed storage, BOA constructors and dispatch.  -*- lexical-binding: t; -*-

(require 'cl-lib)

(cl-defstruct (miriel-pos (:constructor miriel-point (x &optional y)))
  (x 1 :read-only t) (y 2) label)
(cl-defstruct (miriel-pos3 (:include miriel-pos (y 12)) (:conc-name m3-))
  (z 30))
(cl-defstruct (miriel-entry (:type list) :named (:initial-offset 1)) a b)
(cl-defstruct (miriel-pair (:type vector) (:constructor miriel-pair (left right)))
  left right)

(cl-defmethod miriel-shape ((x miriel-pos)) (list (miriel-pos-x x) (miriel-pos-y x)))
(cl-defmethod miriel-shape ((x miriel-pos3))
  (append (cl-call-next-method) (list (m3-z x))))

(cl-deftype miriel-nat (&optional upper) `(integer 0 ,upper))

(defun miriel-test-cycle ()
  (let ((params (list nil)))
    (setcar params params)
    (condition-case err
        (macroexpand (list 'cl-defstruct
                           (list 'bad (list :constructor 'make-bad params))))
      (circular-list (car err)))))

(let* ((position (make-miriel-pos3 :x 7))
       (other (copy-miriel-pos3 position))
       (entry (make-miriel-entry :b 3))
       (pair (miriel-pair 'a 'b))
       (record #s(miriel-raw hello 99)))
  (list
   (recordp position) (vectorp position) (type-of position)
   (miriel-pos-p position) (cl-typep position 'miriel-pos)
   (miriel-shape position)
   (cl-struct-slot-offset 'miriel-pos3 'z)
   (setf (m3-z other) 13)
   (setf (cl-struct-slot-value 'miriel-pos 'y other) 11)
   (condition-case nil
       (eval '(setf (miriel-pos-x item) 10) (list (cons 'item other)))
     (error 'read-only))
   (miriel-shape other) (m3-z position)
   (miriel-point 8)
   (progn (setf (miriel-entry-a entry) 17) entry)
   (progn (setf (miriel-pair-right pair) 8) pair)
   (eq (type-of record) 'miriel-raw)
   (equal record (record 'miriel-raw 'hello 99))
   (cl-typep 17 'miriel-nat) (cl-typep 4 '(miriel-nat 3))
   (cl-typep 22 '(or null (and (integer (20) 23) (satisfies cl-evenp))))
   (cl-typecase position (miriel-pos 'yes) (otherwise 'no))))
