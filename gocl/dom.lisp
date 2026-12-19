(in-package #:gocl)

(js:define-module "react-dom/client" :package :react-dom)

(import 'react:el)

;; Dynamic children are passed as one array. Each element supplies a key.
(defmacro elements ((index count) &body body)
  (let ((items (gensym)))
    `(let ((,items (js:array)))
       (dotimes (,index ,count ,items)
         (js:invoke ,items "push" (progn ,@body))))))

(defun attribute (node name)
  (js:from-js (js:invoke node "getAttribute" name)))

(defun property (node name)
  (js:from-js (js:property node name)))

(defun closest (event selector)
  (let ((node (js:invoke (js:property event "target") "closest" selector)))
    (unless (js:strict-equal node js:+null+) node)))

(defun query (root selector)
  (js:invoke root "querySelector" selector))
