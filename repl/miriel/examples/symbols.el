;;; -*- lexical-binding: t; -*-

(defvar fare 3 "How many credits one ride costs.")

(defun fare (rides)
  "Calculate the total for RIDES at the current fare."
  (* rides fare))

(put 'fare 'unit 'credits)

(list (fare 4)
      (let ((fare 2)) (fare 4))
      fare
      (get 'fare 'unit))
