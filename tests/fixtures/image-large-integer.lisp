(in-package #:cl-user)

;; Keep every 15-bit limb byte-sized so the image uses packed storage.
;; Mark both sides of each 1 MiB transfer boundary and the low end.
(defun image-large-integer (chunk)
  (let ((shift (* 15 (1- chunk))))
    (+ 17 (ash (+ 31 (ash 129 15)) shift)
          (ash (+ 211 (ash 255 15)) (+ shift (* 15 chunk))))))

(defparameter *image-large-integer* (image-large-integer 1048576))

(defun check-image-large-integer ()
  (= *image-large-integer* (image-large-integer 1048576)))

(values)
