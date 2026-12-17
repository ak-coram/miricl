(in-package #:gocl)

(js:define-module "react")
(js:define-module "react-dom/client" :package :react-dom)

;; Keep React's exact property spellings. Evaluate the tag, each property
;; value and each child once, from left to right, for HTML, SVG and classes.
(defmacro props (&rest attributes)
  (unless (evenp (length attributes)) (error "Expected property/value pairs."))
  (let ((object (gensym)))
    `(let ((,object (js:new (js:global "Object"))))
       ,@(loop for (name value) on attributes by #'cddr
               collect `(setf (js:property ,object ,name) ,value))
       ,object)))

(defmacro el (type attributes &body children)
  `(react:create-element ,type ,(if attributes `(props ,@attributes) 'js:+null+)
                         ,@children))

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
