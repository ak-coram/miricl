(in-package #:cl-user)

;; A consumer may load the resulting FASL with a different build target.
(defmacro compiled-target ()
  (list 'quote (miricl:build-target)))

(defun cached-provider ()
  (compiled-target))
