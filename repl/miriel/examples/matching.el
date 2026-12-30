;;; -*- lexical-binding: t; -*-
;; Backquotes describe the expected shape. A comma introduces a binding.
(require 'pcase)
(require 'seq)

(defun stock-change (event)
  (pcase event
    (`(delivery ,units) units)
    (`(sale ,units) (- units))
    (`(return ,units unopened) units)
    (_ 0)))

(let ((events '((delivery 24) (sale 8) (return 2 opened)
                (return 3 unopened) (sale 4))))
  (seq-reduce #'+ (seq-map #'stock-change events) 0))
