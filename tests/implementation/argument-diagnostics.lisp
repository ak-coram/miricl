;;;; Each section is a separate submission to the same evaluator.
;;; @hir
(setq miricl-compiler:*compile-evaluations* :interpreted)

;;; @definitions
(defun charge (item count) (* item count))
(defun discount (price &optional rate) (if rate (- price rate) price))
(defun sum-charges (first second &rest others) (apply #'+ first second others))
(defvar *uses* 0)
(defun estimate (price &key (count (progn (incf *uses*) 1))) (* price count))
(defun call-with-arguments (f arguments) (apply f arguments))
(defun fixed-arguments (f arguments) (apply f 1 2 arguments))
(defun apply-pair (arguments) (apply (lambda (a b) (+ a b)) arguments))
(defun circular-tail ()
  (let ((tail (list 1)))
    (setf (cdr tail) tail)
    (call-with-arguments #'charge tail)))
(defclass order-line () ((amount :initarg :amount)))
(defgeneric unit-price (amount &optional rate))
(defmethod unit-price ((amount integer) &optional (rate 2)) (* rate amount))
(defgeneric line-cost (item &key count))
(defmethod line-cost ((item order-line) &key count)
  (* (slot-value item 'amount) count))
(defmethod line-cost (item &key count packaging)
  (list item count packaging))

;;; @one
(charge 1)
;;; @repeated
(+ "same" "same")
;;; @late
(+ 1 2 3 4 5 6 7 8 9 nil)
;;; @single
(- "no")
;;; @product
(* 3 4 "no")
;;; @quotient
(/ 24 6 "no")
;;; @ordered
(< 1 #c(2 3))
;;; @order-first
(>= :bad 0)
;;; @distinct
(/= 3 2 1 :bad)
;;; @maximum
(max 1 :bad)
;;; @step
(1- nil)
;;; @dynamic
(apply #'+ 1 (list "two"))
;;; @inner
(+ 1 (funcall #'+ 2 "two"))
;;; @numeric-condition
(handler-case (funcall #'+ 1 nil)
  (type-error (c) (and (null (type-error-datum c)) (eq 'number (type-error-expected-type c)))))
;;; @extra
(funcall #'charge 1 2 3)
;;; @optional
(funcall #'discount 1 2 3)
;;; @missing
(apply #'discount nil)
;;; @unbounded
(sum-charges 1)
;;; @spliced
(fixed-arguments #'charge '(3 4))
;;; @pair
(apply-pair '(4))
;;; @primitive
(funcall #'cons 4)
;;; @unary
(-)
;;; @comparison
(string= "one")
;;; @character
(funcall #'char=)
;;; @sequence
(substitute :new :old)
;;; @apply
(funcall #'apply #'charge)
;;; @generic-missing
(unit-price)
;;; @generic-extra
(call-with-arguments #'unit-price '(1 2 3))
;;; @unknown
(estimate 10 :cout 2)
;;; @nil
(estimate 10 nil 2)
;;; @invalid
(call-with-arguments #'estimate '(10 42 1))
;;; @odd
(call-with-arguments #'estimate '(10 :count 3 :price))
;;; @duplicate
(estimate 10 :cout 2 :allow-other-keys nil :allow-other-keys t)
;;; @primitive-unknown
(find 2 '(1 2 3) :kye nil)
;;; @primitive-odd
(string= "a" "b" :start1)
;;; @stream-odd
(write-string "discard" nil :end)
;;; @package
(make-package "DIAGNOSTIC-PACKAGE" :nickanmes nil)
;;; @unpublished
(null (find-package "DIAGNOSTIC-PACKAGE"))
;;; @initarg
(make-instance 'order-line :amout 3)
;;; @generic-unknown
(line-cost :sample :cout 2)
;;; @generic-odd
(call-with-arguments #'line-cost '(:sample :count))
;;; @generic-ok
;; A less specific applicable method declares the additional valid key.
(line-cost (make-instance 'order-line :amount 3) :count 2 :packaging :box)
;;; @dotted
(call-with-arguments #'charge '(1 . 2))
;;; @circular
(circular-tail)
;;; @bad-pair
(apply-pair 42)
;;; @preserve
(let ((tail (cons 1 2)))
  (handler-case (fixed-arguments #'charge tail)
    (type-error (condition) (eq (type-error-datum condition) tail))))
;;; @ok
(let ((*uses* 0))
  (list (estimate 10 :cout 3 :allow-other-keys t :allow-other-keys nil)
        *uses* (estimate 5 :count 3 :count 7) *uses* (charge 3 4)))
