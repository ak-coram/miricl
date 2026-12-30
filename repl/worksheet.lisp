(defpackage #:worksheet
  (:use #:cl)
  (:export #:build))
(in-package #:worksheet)

(defun build (name)
  (let* ((language (cond ((equal name "miricl-repl") "miricl")
                         ((equal name "miriclj-repl") "miriclj")
                         ((equal name "miriel-repl") "miriel")
                         ((equal name "worksheet") "")
                         (t (error "Unknown worksheet system ~S." name))))
         (packager (js:require-module "./package.mjs")))
    ;; The editor runs in the document. The evaluator and example modules
    ;; run in the worker. Package each for its own JavaScript environment.
    (js:await-invoke packager "build" name language)
    (format t "Wrote build/~A~%" (if (zerop (length language))
                                     "app.mjs" (concatenate 'string language ".html")))))
