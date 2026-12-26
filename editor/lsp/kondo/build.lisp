;;;; COMPILE-LIBRARY executes the initializers during compilation. Loading
;;;; this unit again would redefine the parser's records and protocols.
(in-package #:cl-user)

(defun compile-kondo-unit (source target)
  (load "/miriclj/load-core.lisp")
  (with-open-file (files source)
    (funcall (find-symbol "COMPILE-LIBRARY" :miriclj)
             (loop for file = (read-line files nil nil) while file collect file)
             "/editor/kondo-portable.wasm" :native target :direct-linking t)))

(push (cons "/editor/lsp/kondo/sources.txt" #'compile-kondo-unit) *editor-unit-compilers*)
