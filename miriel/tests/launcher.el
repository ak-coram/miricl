#!/usr/bin/env miriel
;;; -*- lexical-binding: t; -*-
(defvar miriel-origin (list load-file-name load-in-progress lexical-binding))
(defun miriel-make-adder (step) (lambda (n) (+ n step)))
(defvar miriel-add (miriel-make-adder 2))
(provide 'launcher)
