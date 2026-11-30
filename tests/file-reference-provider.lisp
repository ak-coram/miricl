(in-package :cl-user)

(defun file-reference-external (pair) (car pair))

(defun file-reference-word-add (left right)
  (declare (type (unsigned-byte 32) left right))
  (ldb (byte 32 0) (+ left right)))
