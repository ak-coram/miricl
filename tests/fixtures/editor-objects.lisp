;;;; Ordinary application objects shared with the two live inspectors.
(defpackage #:editor-inspection
  (:use #:cl)
  (:export #:fixture #:reset #:sample #:payload #:marker #:touch #:item #:replace-cheeses))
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
  ;; Only the live inspector should retain these foreign objects.
  (case key
    (:javascript
     (let ((platter (js:object "cheeses" (js:array "Saras del Fen" (string server)))))
       (js:invoke (js:global "Object") "defineProperty" platter "price"
                  (js:object "get" (js:global "Date") "enumerable" t))
       platter))
    (:javascript-array
     (let ((array (js:new (js:global "Array") 610)))
       (setf (js:ref array 609) "last-page")
       array))
    (otherwise (getf (gethash server *samples*) key))))

(defun replace-cheeses (platter)
  (let ((old (js:ref platter "cheeses")))
    (setf (js:ref platter "cheeses") (js:array "Çuç di Mont")
          (js:ref old 0) "changed-original")
    t))

(defun inspect-custom (object)
  (incf (touch object))
  (list "Specialized client inspector " (list :value (touch object))))

#+swank
(defmethod swank::emacs-inspect ((object custom)) (inspect-custom object))
#+slynk
(defmethod slynk::emacs-inspect ((object custom)) (inspect-custom object))

(in-package #:cl-user)
