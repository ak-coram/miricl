;;; define
(in-package #:cl-user)
(defparameter *api* (js:module "worksheet"))
;;; rebind
(setf *api* (js:module "other-api"))
;;; clear
(setf *api* nil)
