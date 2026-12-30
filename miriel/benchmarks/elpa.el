;;; Deterministic inputs for GNU ELPA elisp-benchmarks  -*- lexical-binding: t; -*-

(defun miriel-bench-fibn () (elb-fibn 3 32))
(defun miriel-bench-fibn-tc () (elb-fibn-tc 1 0 32))
(defun miriel-bench-fibn-rec () (elb-fibn-rec 10))

(defun miriel-bench-bubble ()
  (equal (elb-bubble (list 5 1 3 2 4)) '(1 2 3 4 5)))

(defun miriel-bench-bubble-no-cons ()
  (let ((items (list 5 1 3 2 4)))
    (elb-bubble-no-cons items)
    (equal items '(1 2 3 4 5))))

(defun miriel-bench-inclist ()
  (equal (elb-inclist (list 0 3 6)) '(1 4 7)))

(defun miriel-bench-listlen-tc ()
  (elb-listlen-tc '(a b c d e f g h) 0))

(defun miriel-bench-map-closure ()
  (elb-map-closure '(100 250 251 750 751 200 900 600)))
