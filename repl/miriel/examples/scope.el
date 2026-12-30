;;; -*- lexical-binding: t; -*-

(let ((x 10))
  (let ((bump (lambda () (setq x (1+ x)))))
    (list (let ((x 20)) (funcall bump)) x)))
