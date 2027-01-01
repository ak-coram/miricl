;;;; Math on Elisp integers and binary64 floats. Common Lisp transcendental
;;;; functions can return complex numbers where Emacs returns a NaN.
(in-package #:miriel)

(defun el-nan () (miricl:bits-float #x7ff8000000000000 0d0))
(defun el-infinity (&optional negative)
  (miricl:bits-float (if negative #xfff0000000000000 #x7ff0000000000000) 0d0))
(defun el-nan-p (x)
  (and (floatp x) (> (logand #x7fffffffffffffff (miricl:float-bits x)) #x7ff0000000000000)))
(defun el-infinite-p (x)
  (and (floatp x) (= (logand #x7fffffffffffffff (miricl:float-bits x)) #x7ff0000000000000)))

(defun el-require-float (x)
  (unless (floatp x) (el-wrong-type "floatp" x))
  x)

(defun el-double (x)
  (unless (realp x) (el-wrong-type "numberp" x))
  (float x 0d0))

(el-defconst (el-intern "float-pi") pi)
(el-defconst (el-intern "float-e") 2.718281828459045d0)

(def-el "isnan" (x) (el-nan-p (el-require-float x)))
(def-el "copysign" (x1 x2)
  (el-require-float x1)
  (float-sign (el-require-float x2) x1))
(def-el "frexp" (x)
  "Return (SIGNIFICAND . EXPONENT) in base 2."
  (let ((number (el-double x)))
    (if (or (el-nan-p number) (el-infinite-p number) (zerop number))
        (cons number 0)
        (multiple-value-bind (s e sign) (decode-float number)
          (cons (* s sign) e)))))
(def-el "ldexp" (s e)
  (unless (integerp e) (el-wrong-type "integerp" e))
  (scale-float (el-double s) e))
(def-el "logb" (x)
  (cond ((not (realp x)) (el-wrong-type "numberp" x))
        ((el-nan-p x) x)
        ((el-infinite-p x) (abs x))
        ((zerop x) (el-infinity t))
        ((integerp x) (1- (integer-length (abs x))))
        (t (1- (nth-value 1 (decode-float x))))))

(dolist (op '(floor ceiling truncate round))
  (let ((fn (symbol-function op)))
    (el-guarded-entries
     (el-register (string-downcase (symbol-name op)) '(number &optional divisor)
       (lambda (n &optional d)
         (unless (realp n) (el-wrong-type "numberp" n))
         (unless (or (null d) (realp d)) (el-wrong-type "numberp" d))
         (when (and d (zerop d)) (el-signal "arith-error"))
         (cond ((and (null d) (integerp n)) n)
               ((or (el-infinite-p n) (el-nan-p n) (el-nan-p d))
                (el-signal "overflow-error"))
               ((null d) (funcall fn n))
               ((el-infinite-p d) 0)
               ;; Emacs divides the exact binary values, including subnormals.
               ;; Rounding the quotient as a double first can lose integer bits.
               (t (funcall fn (rational n) (rational d))))))
     ((n) :integers n)
     ((n d) (and (integerp n) (or (null d) (el-nonzero-integer-p d)))
      (if d (values (funcall fn n d)) n)))))

(dolist (op '(ffloor fceiling ftruncate fround))
  (let ((fn (symbol-function op)))
    (el-register (string-downcase (symbol-name op)) '(float)
                 (lambda (x)
                   (el-require-float x)
                   (if (or (el-nan-p x) (el-infinite-p x)) x (funcall fn x))))))

(dolist (op '(sin cos tan asin acos exp sqrt))
  (let ((fn (symbol-function op)))
    (el-register (string-downcase (symbol-name op)) '(arg)
                 (lambda (x)
                   (let ((value (funcall fn (el-double x))))
                     (if (complexp value) (el-nan) value))))))

(def-el "atan" (y &optional x)
  (if x (atan (el-double y) (el-double x)) (atan (el-double y))))
(def-el "log" (arg &optional base)
  (let ((x (el-double arg)) (b (and base (el-double base))))
    (cond ((or (minusp x) (and b (minusp b))) (el-nan))
          ((null b) (log x))
          ;; Use log10(e) directly to avoid dividing by a rounded log(10).
          ((= b 10) (* (log x) 0.43429448190325182765d0))
          (t (/ (log x) (log b))))))

(defun el-float-power (base exponent)
  ;; GNU converts both operands to binary64 before testing parity.
  (cond
    ((or (zerop exponent) (= base 1d0)) 1d0)
    ((el-nan-p base) base)
    ((el-nan-p exponent) exponent)
    ((el-infinite-p exponent) (expt base exponent))
    (t
     (let* ((n (rational exponent))
            (b (and (integerp n) (minusp n) (>= (abs base) 2)
                    (not (el-infinite-p base)) (rational base))))
       (cond
         ;; Round the exact reciprocal power once. The lower bound on
         ;; the denominator also bounds the size of the exact computation.
         ((integerp b)
          (if (< (* n (1- (integer-length (abs b)))) -1074)
              ;; Half the least binary64 subnormal rounds to signed zero.
              (if (and (minusp b) (oddp n)) -0d0 0d0)
              (el-double (expt b n))))
         ;; Only odd integer powers retain the sign of -0 or -infinity.
         ((integerp n) (expt base n))
         ((or (zerop base) (el-infinite-p base)) (expt (abs base) exponent))
         ((minusp base) (el-nan))
         (t (expt base exponent)))))))

(def-el "expt" (arg1 arg2)
  (if (and (integerp arg1) (integerp arg2) (not (minusp arg2)))
      (expt arg1 arg2)
      (el-float-power (el-double arg1) (el-double arg2))))
