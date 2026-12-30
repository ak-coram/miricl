;;; Core language workloads  -*- lexical-binding: t; -*-

;; Report the call overhead separately. It is included in every timing.
(defun miriel-bench-empty () 42)

(defun miriel-bench-list ()
  (let ((xs nil) (i 64))
    (while (> i 0)
      (push i xs)
      (setq i (1- i)))
    (cl-reduce #'+ xs)))

(defun miriel-bench-closure ()
  (let ((sum 0))
    (mapc (lambda (item) (setq sum (+ sum (* item item))))
          '(1 2 3 4 5 6 7 8 9 10))
    sum))

(defvar miriel-bench-special 3)

(defun miriel-bench-bound-value ()
  miriel-bench-special)

(defun miriel-bench-bind ()
  (let ((sum 0))
    (dotimes (i 20)
      (let ((miriel-bench-special i))
        (setq sum (+ sum (miriel-bench-bound-value)))))
    (+ sum (miriel-bench-bound-value))))

(defun miriel-bench-vector ()
  (let ((v (make-vector 32 0)))
    (dotimes (i (length v))
      (aset v i (* i i)))
    (aref v 31)))
