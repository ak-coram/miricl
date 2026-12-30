;;; -*- lexical-binding: t; -*-

(defun seats (rows)
  "Count the seats in ROWS, with one seat in the first row."
  (if (= rows 0)
      0
    (+ rows (seats (1- rows)))))

(seats 8)
