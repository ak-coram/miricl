(in-package #:cl-user)

(defun packed-integer-case (family width)
  (let* ((signed (eq family 'signed-byte))
         (type (list family width))
         (limit (ash 1 (if signed (1- width) width)))
         (low (if signed (- limit) 0))
         (high (1- limit))
         (slots (floor 128 (ash 1 (integer-length (1- width)))))
         (array (make-array (+ slots 2) :element-type type :initial-element low)))
    (assert (equal (upgraded-array-element-type type) (array-element-type array)))
    (assert (typep array (list 'simple-array type '(*))))
    (assert (or (equal (array-element-type array) type)
                (and signed (= width 64) (eq (array-element-type array) 'fixnum))
                (and (not signed) (= width 1) (eq (array-element-type array) 'bit))))
    (assert (= high (setf (aref array slots) high)))
    (assert (= low (aref array (1- slots)) (aref array (1+ slots))))
    (dolist (invalid (list (1- low) (1+ high)))
      (assert (handler-case (progn (setf (aref array slots) invalid) nil)
                (type-error () (= high (aref array slots))))))
    (list array slots high low)))

(defparameter *packed-integer-cases*
  (loop for family in '(unsigned-byte signed-byte) append
    (loop for width in (if (eq family 'signed-byte)
                           '(1 2 3 4 7 8 15 16 31 32 63 64 127 128)
                           '(1 2 4 8 16 32 64 128))
          collect (packed-integer-case family width))))

(defparameter *packed-characters*
  (make-array 7 :element-type 'base-char :initial-element (code-char #x1f642)))
(defparameter *packed-bits* (read-from-string "#130*01"))
(defparameter *packed-identities* (make-hash-table :test 'eq))

(defun check-packed-round-trip ()
  (and (every (lambda (entry)
                (destructuring-bind (array index high low) entry
                  (and (= (aref array index) high)
                       (= (aref array (1+ index)) (aref array (1- index)) low))))
              *packed-integer-cases*)
       (stringp *packed-characters*) (simple-bit-vector-p *packed-bits*)
       (eq (gethash *packed-bits* *packed-identities*) *packed-characters*)
       (= (char-code (schar *packed-characters* 4)) #x1f642)
       (= (bit *packed-bits* 127) 1) (= (sbit *packed-bits* 128) 0)
       (= (sbit *packed-bits* 129) 1)))

(setf (gethash *packed-bits* *packed-identities*) *packed-characters*
      (sbit *packed-bits* 128) 0)
(assert (check-packed-round-trip))
