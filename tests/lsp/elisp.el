;;; definitions
;;; -*- lexical-binding: t; -*-
(defun Sample (x &optional y)
  "Combine two numbers."
  (+ x (or y 0)))
(defun sample (x y) (* x y))
;;; caller
;;; -*- lexical-binding: t; -*-
(let ((Sample 1))
  (list Sample (Sample 42)))
(Sample 1 2 3)
(sample 1)
(car)
;;; problems
;;; -*- lexical-binding: t; -*-
(let ((never-used 3)) (unknown-op undefined-value))
;;; valid
;;; -*- lexical-binding: t; -*-
(let* ((π 2) (product (* π 3)))
  (list (1+ 2) product "str ; ()" ?\) ?\; [x (not-a-function)] '(x (not-a-function))))
;;; project
(require 'helpers)
(list "🦊" (measure 1))
;;; explicit
(require 'helpers "helpers")
(measure 2)
;;; modules
(js-module "widget/client")
(js-get (js-module "widget/client") "render")
(js-invoke (js-module "widget/client") "render" 42)
(js-get field "render")
"widget/client"
;;; provider
(defun measure (n) "Measure N." (+ n 2))
(provide 'helpers)
;;; unsaved
(defun measure (n factor) (* n factor))
(provide 'helpers)
;;; shadow
;;; -*- lexical-binding: t; -*-
(let ((x 10))
  (let ((x (1+ x)))
    (list x 'x))
  x)
;;; indent
(defun f (x)
(let ((a 1)
(b x))
(if a
(+ b
3)
2)))
;;; aligned
(defun f (x)
  (let ((a 1)
        (b x))
    (if a
        (+ b
           3)
      2)))
;;; primitive
(identity 'value)
;;; live
(defun from-session (n) "Keep N." n)
(setq live-counter 7)
;;; live-caller
(from-session)
;;; live-variable
;;; -*- lexical-binding: t; -*-
(1+ live-counter)
;;; malformed
(list [1 2)
;;; inert
(defmacro never-run () (setq should-stay-uninterned 12))
(never-run)
;;; macro
;;; -*- lexical-binding: t; -*-
(defmacro with-key (pair &rest body)
  `(let (,pair) ,@body))
(with-key (x 1) x 3)
(with-key)
(defun no-arguments nil 42)
(no-arguments 1)
;;; complete
(let ((local-value 1))
  (list loc
;;; instring
(list "Sample")
;;; preprocessor
(require 'cl-lib)
(cl-mapcar #'+ [1 2] '(3 4))
;;; classes
;;; -*- lexical-binding: t; -*-
(require 'eieio)
(defclass bin ()
  ((count :initarg :count :accessor bin-count)))
(defclass basket (bin) ())
(cl-defgeneric tally (box) (:documentation "Count items."))
(cl-defmethod tally ((box bin)) (bin-count box))
(cl-defmethod tally :after ((box basket)) (oref box count))
(let ((box (make-instance 'basket :count 3)))
  (list (tally box) (basket-p box) (bin-count box)))
(tally)
;;; structures
;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(cl-defstruct point x (y 0))
(cl-defstruct (pin (:include point) (:conc-name at-)
                   (:constructor nil) (:constructor pin-at (x y))
                   (:predicate marker-p) (:copier nil))
  label)
(let ((p (pin-at 1 2)))
  (list (at-x p) (at-label p) (marker-p p) (cl-typep p 'pin)))
(copy-point (make-point :x 42))
(pin-at 1)
(point-p)
(make-pin)
(copy-pin 1)
(cl-defstruct (pair (:type list)) a b)
(pair-p 1)
(cl-deftype whole () 'integer)
(cl-typep 1 'whole)
