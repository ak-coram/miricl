;;; forms
(let ((x "🎵")
      (y 2))
  (list x y))
(let* ((x 1)
       (y x))
  (+ x y))
(let ((x 1))
  (asdasda sdasdasds x))
(cl:let ((x 1))
  (print x))
(LET ((λ 2))
  ;; A comment with an unmatched (
  (print λ))
(λ-call first
        second)
(if test
    (yes)
    (no))
(flet ((foo (x)
         (print x)))
  (foo 42))
(with-output-to-string (s)
  (print 42 s))
;;; macros
(defmacro surround (value &body forms)
  (error "Do not expand"))
(surround t
  (print :ok))
(macrolet ((nested (value &body forms)
             (error "Do not expand")))
  (nested t
    (print :ok)))
(nested t
        (print :ordinary))
;;; literals
(let ((note "🎵
           (literal text"))
  #| An unmatched (
         #| nested |#
   |#
  (print note))
;;; installed
(in-package :cl-user)
(defmacro worksheet-indent-check (test &body forms)
  (declare (ignore test forms))
  (error "The indenter must not expand this macro"))
;;; invocation
(worksheet-indent-check t
  (print :ok))
