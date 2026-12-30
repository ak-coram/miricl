;;; -*- lexical-binding: t; -*-

(let ((total 0)
      (entries (js-array 6 14 22)))
  (js-invoke entries "forEach"
             (lambda (value _index _array)
               (setq total (+ total value))))
  total)
