;;;; The pinned packages.lisp only needs DEFINE-PACKAGE from the full
;;;; filesystem loader. Its package variance handling is SBCL-specific.
(defpackage #:swank-loader
  (:use #:cl)
  (:export #:define-package #:*started-from-emacs*))
(in-package #:swank-loader)
(defvar *started-from-emacs* nil)
(defmacro define-package (name &rest options)
  `(defpackage ,name ,@options))
