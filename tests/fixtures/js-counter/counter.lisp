(defpackage #:counter
  (:use #:cl)
  (:export #:mount #:unmount #:redraw))
(in-package #:counter)
(js:define-module "react")
(js:define-module "react-dom/client" :package :dom)

(defvar *clicks* 0)
(defvar *root* nil)

(defun button (&rest props)
  (declare (ignore props))
  (let* ((state (react:use-state *clicks*))
         (update (js:property state 1))
         (click (js:callback (lambda (event)
                               (declare (ignore event))
                               (js:call update (incf *clicks*))))))
    (react:create-element "button" (js:object "onClick" click) (js:property state 0))))

(defun redraw ()
  (when *root*
    (js:invoke *root* "render" (react:create-element (js:callback #'button) js:+null+)))
  (values))

(defun unmount ()
  (when *root* (js:invoke *root* "unmount") (setf *root* nil))
  (values))

(defun mount ()
  (unmount)
  (setf *root* (dom:create-root (js:invoke (js:global "document") "getElementById" "app")))
  (redraw))
