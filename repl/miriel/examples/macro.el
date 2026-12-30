;;; -*- lexical-binding: t; -*-

(defmacro report-when (condition &rest body)
  (declare (indent 1))
  `(if ,condition (progn ,@body) 'pending))

(let ((due t))
  (report-when due
    (message "Counting today's orders")
    (+ 19 23)))
