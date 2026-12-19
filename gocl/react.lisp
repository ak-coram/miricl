;;;; React owns instance lifetime. Each JS constructor closes over a class
;;;; name, and each instance's methods close over its own Lisp peer.
(defpackage #:react
  (:use #:cl)
  (:export #:component #:pure-component #:render #:component-did-mount
           #:component-did-update #:component-will-unmount
           #:props #:prop #:state #:set-state #:force-update
           #:el #:clear-constructors))
(in-package #:react)

(js:define-module "react" :package :react-js)

(defclass component ()
  ((receiver :initarg :receiver :reader receiver)))

(defclass pure-component (component) ())

(defun props (self) (js:property (receiver self) "props"))
(defun prop (self name) (js:from-js (js:property (props self) name)))
(defun state (self) (js:property (receiver self) "state"))
(defun set-state (self change) (js:invoke (receiver self) "setState" change))
(defun force-update (self) (js:invoke (receiver self) "forceUpdate"))

(defgeneric render (self))
(defgeneric component-did-mount (self))
(defgeneric component-did-update (self previous-props previous-state snapshot))
(defgeneric component-will-unmount (self))

(defmethod component-did-mount ((self component)))
(defmethod component-did-update ((self component) previous-props previous-state snapshot)
  (declare (ignore previous-props previous-state snapshot)))
(defmethod component-will-unmount ((self component)))

(defun initialize-component (class receiver)
  (let ((self (make-instance class :receiver receiver)))
    (setf (js:property receiver "render")
          (js:callback (lambda () (render self)))
          (js:property receiver "componentDidMount")
          (js:callback (lambda () (component-did-mount self) js:+undefined+))
          (js:property receiver "componentDidUpdate")
          (js:callback (lambda (props state snapshot)
                         (component-did-update self props state snapshot)
                         js:+undefined+))
          (js:property receiver "componentWillUnmount")
          (js:callback (lambda () (component-will-unmount self) js:+undefined+))))
  js:+undefined+)

;; Keep element types stable across renders and live method redefinition.
;; Drop the JS references after the last root unmounts, before image save.
(defvar *constructors* (make-hash-table))

(defun clear-constructors () (clrhash *constructors*) (values))

(defun element-type (type)
  (if (symbolp type)
      (or (gethash type *constructors*)
          (let* ((base (cond ((subtypep type 'pure-component) react-js:pure-component)
                             ((subtypep type 'component) react-js:component)
                             (t (error "~S is not a React component class." type))))
                 (class (js:subclass base "constructor"
                          (lambda (receiver &rest arguments)
                            (declare (ignore arguments))
                            (initialize-component type receiver)))))
            (setf (js:property class "displayName") (symbol-name type)
                  (gethash type *constructors*) class)))
      type))

(defmacro el (type attributes &body children)
  "Use a quoted CLOS class name, DOM tag or JS constructor as TYPE."
  (unless (evenp (length attributes)) (error "Expected property/value pairs."))
  `(react-js:create-element (element-type ,type)
                            ,(if attributes `(js:object ,@attributes) 'js:+null+)
                            ,@children))
