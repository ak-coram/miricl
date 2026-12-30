;;;; Load in a Node VM configured to build browser source.
(in-package #:cl-user)

(defmacro unselected-backend () (error "Unselected target reached macro expansion."))
(defun test-target-choice (x)
  (miricl:target-case
    (:browser (values :browser (1+ x)))
    (:node (unselected-backend))
    (otherwise (unselected-backend))))

(assert (equal (multiple-value-list (test-target-choice 41)) '(:browser 42)))
(assert (eq (miricl:host-kind) :node))
(assert (eq (miricl:build-target) :browser))
(assert (equal (macroexpand-1 '(miricl:target-case (:browser (values x)) (:node nil)))
               '(progn (values x))))

(dolist (bad '((miricl:target-case (:wasi 0))
               (miricl:target-case (:browser 1) (:browser 2))
               (miricl:target-case (:browser . 42))
               (miricl:target-case (:invalid))
               (miricl:target-case (otherwise 0) (:browser 3))))
  (assert (handler-case (progn (macroexpand-1 bad) nil) (error () t))))
(dolist (bad '((:node :node) (:browser . :node) (:node :all) :unknown))
  (assert (handler-case (progn (miricl:select-build-target bad) nil) (error () t))))
(assert (eq (miricl:build-target) :browser))

(miricl:select-build-target '(:node :browser))
(let ((copy (miricl:build-target)))
  (setf (car copy) :wasi)
  (assert (equal (miricl:build-target) '(:browser :node))))
(defun test-multi-target (value)
  (miricl:target-case
    (:browser (- value))
    (:node value)
    (:wasi (unselected-backend))))
(assert (= 42 (test-multi-target 42)))
;; Changing the selection affects subsequent compilations only.
(assert (eq (test-target-choice 0) :browser))
