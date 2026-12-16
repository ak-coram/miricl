;;;; Check retentive LOAD in a live application, including an independently
;;;; specialized stream and an application-owned nickname.
(defpackage #:nrepl-library-test (:use #:cl))
(in-package #:nrepl-library-test)

(defclass sink (miricl-gray:fundamental-character-output-stream)
  ((seen :initform nil :accessor last-character)))
(defmethod miricl-gray:stream-write-char ((stream sink) c)
  (setf (last-character stream) c))

(miricl-packages:add-package-local-nickname "APP-CLJ" :miriclj)
(defparameter *sink* (make-instance 'sink))
(defparameter *class* (find-class 'miricl-gray:fundamental-character-output-stream))
(defparameter *writer* #'miricl-gray:stream-write-char)

(defun check ()
  (assert (eq *class* (find-class 'miricl-gray:fundamental-character-output-stream)))
  (assert (eq *writer* #'miricl-gray:stream-write-char))
  (assert (eq (find-package :miriclj) (cdr (assoc "APP-CLJ"
    (miricl-packages:package-local-nicknames :nrepl-library-test) :test #'equal))))
  (write-char #\Ω *sink*)
  (assert (eql #\Ω (last-character *sink*)))
  (setf (last-character *sink*) nil))
(check)
