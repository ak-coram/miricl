(in-package :cl-user)

(defparameter *soundness-graph* '#1=("λ𝄞" #2=(:shared) #2# . #1#))

;; The first element is also an interior tail. Following the CDRs must
;; preserve that pending reference, the back edge and the dotted end.
(defparameter *soundness-fork* '#1=(#2=(:shared . :end) #1# . #2#))
(assert (and (eq (car *soundness-fork*) (cddr *soundness-fork*))
             (eq (second *soundness-fork*) *soundness-fork*)
             (equal (car *soundness-fork*) '(:shared . :end))))

(defparameter *soundness-functions*
  '#.(funcall (miricl-compiler:compile-hir
               '(lambda (initial)
                  (let ((n initial) (object (list :kept)))
                    (labels ((sum (x) (if (zerop x) n (+ x (sum (1- x))))))
                      (vector #'sum #'sum (lambda (delta) (incf n delta))
                              object (constantly object))))))
              40))
