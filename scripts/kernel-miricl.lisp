;;;; The host session alone preloads miricl. Plain Lisp sessions start
;;;; directly in kernel-host.lisp without requiring ASDF or Quicklisp.
(in-package #:cl-user)
(load (read-line))
(require :asdf)

(let ((root (uiop:ensure-directory-pathname (read-line))))
  (asdf:initialize-source-registry
   `(:source-registry (:directory ,root) :inherit-configuration))
  (asdf:load-asd (truename (merge-pathnames "miricl.asd" root)))
  (ql:quickload :miricl))

(load (merge-pathnames "kernel-host.lisp" *load-truename*))
