(defpackage :lint-provider (:use :cl) (:export :transform))
(in-package :lint-provider)
(defun transform (value) value)
