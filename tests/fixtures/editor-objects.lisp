;;;; Ordinary application objects shared with the two live inspectors.
(defpackage #:editor-inspection
  (:use #:cl)
  (:export #:fixture #:reset #:sample #:payload #:marker #:touch #:item))
(in-package #:editor-inspection)

(defclass fixture ()
  ((payload :initform (make-hash-table) :reader payload)
   (missing)
   (marker :initform :before-refresh :accessor marker)))

(defgeneric item (fixture))
(defmethod item ((fixture fixture))
  "Fetch a value from a nested hash table."
  (gethash :seed (payload fixture)))

(defclass bad-printer () ())
(defmethod print-object ((object bad-printer) stream)
  (declare (ignore stream))
  (error "Failed to print sample."))

(defclass custom () ((counter :initform 0 :accessor touch)))
(defvar *samples* (make-hash-table))

(defun reset (server)
  (let ((object (make-instance 'fixture))
        (vector (make-array 610 :initial-element 7))
        (cycle (list :prefix :loop-start :tail)))
    (setf (gethash :seed (payload object)) :visible-seed
          (aref vector 609) :after-page
          (cdr (last cycle)) (cdr cycle)
          (gethash server *samples*) (list :root object :array vector :cycle cycle
                                           :custom (make-instance 'custom)
                                           :bad (list (make-instance 'bad-printer) :still-visible))))
  :samples-ready)

(defun sample (server key)
  (getf (gethash server *samples*) key))

(defun inspect-custom (object)
  (incf (touch object))
  (list "Specialized client inspector " (list :value (touch object))))

#+swank
(defmethod swank::emacs-inspect ((object custom)) (inspect-custom object))
#+slynk
(defmethod slynk::emacs-inspect ((object custom)) (inspect-custom object))

(in-package #:cl-user)
