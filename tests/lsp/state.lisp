;;; define
(in-package #:cl-user)
(defun lsp-redefined (a) a)
;;; redefine
(defun lsp-redefined () 1)
;;; enable
(pushnew :lsp-experiment *features*)
;;; disable
(setf *features* (remove :lsp-experiment *features*))
