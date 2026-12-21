;;;; Portable server code loaded into an existing miriclj application.
(defpackage #:miriclj.nrepl (:use #:cl #:miriclj.editor))
(in-package #:miriclj.nrepl)

(defvar *version*
  (miriclj::value-assoc nil
    (miriclj::keyword-value "major") 1
    (miriclj::keyword-value "minor") 8
    (miriclj::keyword-value "incremental") 0
    (miriclj::keyword-value "version-string") "1.8.0"))

(unless (miriclj::find-var "nrepl.version/version")
  (miriclj::install-var "nrepl.version" "version" *version*))
