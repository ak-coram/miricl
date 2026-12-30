;;; provider
(in-package #:cl-user)
(defun lsp-live-cell (key) key)
(defun (setf lsp-live-cell) (value key) (list key value))
(defmacro lsp-live-value (form) form)
;;; caller
(lsp-live-cell nil)
(setf (lsp-live-cell nil) 0)
(lsp-live-value 2)
;;; load
(load "/live #1 %.lisp")
;;; stripped
(defun lsp-live-cell (key) (declare (optimize (debug 0))) key)
