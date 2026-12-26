;;; loaded
(in-package #:cl-user)
(defun lsp-project-transform (value) value)
;;; saved
(in-package #:cl-user)
(error "Editor requests must never load this source.")
(defun lsp-project-transform (left right) (list left right))
;;; stripped
(defun lsp-project-transform (left right)
  (declare (optimize (debug 0)))
  (list left right))
(assert (null (miricl-debugger:definition-source 'lsp-project-transform)))
(assert (not (nth-value 1 (miricl-debugger:function-signature 'lsp-project-transform))))
;;; replacement
(defun lsp-project-transform (a b c) (list a b c))
