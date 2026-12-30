;;; -*- lexical-binding: t; -*-

(let ((guests (obarray-make)))
  (dolist (name '("Ada" "Lin" "Ada"))
    (let ((guest (intern name guests)))
      (put guest 'visits (1+ (or (get guest 'visits) 0)))))
  (let ((ada (intern-soft "Ada" guests)))
    (list (symbol-name ada)
          (get ada 'visits)
          (eq ada 'Ada))))
