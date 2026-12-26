;;; example
(let ((x 1))
     (asdasda sdasdasds x))
;;; known
(let ((x 1))
  (+ sdasdasds x))
;;; function
(defun asdasda (a b) (+ a b))
;;; value
(defparameter sdasdasds 9)
;;; macro
(defmacro asdasda (&rest forms) (list 'quote forms))
;;; live
(in-package #:cl-user)
(setf (symbol-value 'sdasdasds) 9)
;;; clear
(makunbound 'sdasdasds)
(fmakunbound 'asdasda)
;;; scopes
(let ((prior 1) (next PRIOR)) (+ prior next))
(flet ((visit (x) (VISIT x))) (visit 1))
(let ((value-only 1)) (VALUE-ONLY value-only))
(flet ((call-only (x) x)) (call-only CALL-ONLY))
(locally (declare (special scoped)) scoped)
SCOPED
#'MISSING-REFERENCE
(defgeneric consume (x))
(consume UNKNOWN-ARG)
(defpackage :other-bindings (:use :cl))
(in-package :other-bindings)
(defvar isolated)
(in-package :cl-user)
ISOLATED
;;; clean
(let* ((seed 1) (next (1+ seed)))
  (flet ((next (x) (+ x next)))
    (next seed)))
(labels ((walk (n &optional (k n))
           (if (plusp k) (walk n (1- k)) n)))
  (walk 3))
(macrolet ((hide (&body forms) (list 'quote forms)))
  (hide absent (missing absent)))
(defmacro capture (&rest forms) (list 'quote forms))
(capture absent (missing absent))
'(missing absent)
(quote (missing absent))
(list :ok t nil 1/2 -1.0d+1 #\x #xA "word" *package*)
(defstruct parcel weight)
(defmethod weight-of ((item parcel))
  (when (parcel-p item) (parcel-weight item)))
(weight-of (make-parcel :weight 3))
(defstruct (package-with-weight (:include parcel) (:conc-name nil)))
(weight (make-package-with-weight))
(future-call future-value)
(defun future-call (item) item)
(defvar future-value 42)
(defpackage :facade (:use :cl) (:export :list))
(defpackage :client-using-facade (:use :facade))
(in-package :client-using-facade)
(list 42)
