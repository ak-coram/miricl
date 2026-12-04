(in-package #:cl-user)

;; Each pair of 32-bit halves has a different occupied byte width. Include
;; negative zero and a NaN payload, whose bits numeric equality cannot check.
(defparameter *image-wide-bits*
  '(0 #x0000003200000017 #x0000321000007654 #x0056341200bc9a78
    #xfedcba9876543210 #x8000000000000000 #x7ff8abcd12345678))

(defparameter *image-wide-floats*
  (map 'vector (lambda (bits) (miricl:bits-float bits 0d0)) *image-wide-bits*))

(defparameter *image-wide-array*
  (make-array (length *image-wide-bits*) :element-type '(unsigned-byte 64)
              :initial-contents *image-wide-bits*))

(defun check-image-wide-values ()
  (and (equal *image-wide-bits* (map 'list #'miricl:float-bits *image-wide-floats*))
       (equal *image-wide-bits* (coerce *image-wide-array* 'list))))

(assert (check-image-wide-values))
(values)
