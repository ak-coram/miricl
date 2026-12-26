;;;; Runs in a fresh compiler image. Only the units named in the manifest
;;;; become part of the portable library. Keep ASDF out of their environment.
(in-package #:cl-user)

(defvar *editor-unit-compilers* nil)
(when (probe-file "/editor/compiler.lisp") (load "/editor/compiler.lisp"))

(defun compile-editor-unit (source number)
  (format t "~&Compiling ~A~%" source)
  (let ((target (format nil "/editor/unit-~D.wasm" number))
        (compiler (cdr (assoc source *editor-unit-compilers* :test #'equal))))
    (when compiler
      (funcall compiler source target)
      (return-from compile-editor-unit target))
    (multiple-value-bind (path warnings failure)
        (compile-file source :output-file target :compact t)
      (declare (ignore warnings))
      (unless (and path (not failure))
        (error "Compilation failed for ~A." source))
      (unless (load path)
        (error "Could not load the compiled unit for ~A." source))
      path)))

(defparameter *editor-units*
  (with-open-file (manifest "/editor/manifest.txt")
    (let ((*features* (cons (intern (string-upcase (read-line manifest)) :keyword)
                            *features*)))
      (loop for source = (read-line manifest nil nil)
            for number from 1
            while source collect (compile-editor-unit source number)))))

(when (probe-file "/editor/check-documentation.lisp")
  (load "/editor/check-documentation.lisp"))
(unless (find-package :uiop)
  (load "/editor/asdf.wasm"))
(uiop:combine-fasls *editor-units* "/editor/library.wasm")
