;;;; Both editors instrument these same live definitions. Keep the calls
;;;; out of line, including those within the same compilation unit.
(defpackage #:editor-instrumentation
  (:use #:cl)
  (:export #:calculate #:delegate #:exercise #:meet #:detached #:disconnect-target
           #:choose #:swank-value #:slynk-value #:swank-test #:slynk-test))
(in-package #:editor-instrumentation)

(defun calculate (number)
  "Return the input and two more values."
  (cond ((null number) (values))
        ((typep number 'condition) (error number))
        (t (values number (+ 2000 number) nil))))

(defun delegate (number)
  (declare (notinline calculate))
  (calculate number))

(defun disconnect-target () :ready)

(defvar *calculate* #'calculate)
(defvar *delegate* #'delegate)
(defvar *target* #'disconnect-target)

(defun exercise (number)
  (declare (notinline delegate))
  (let ((problem (make-condition 'simple-error :format-control "Deliberate failure")))
    (assert (eq problem (handler-case (delegate problem) (error (c) c)))))
  (assert (null (multiple-value-list (delegate nil))))
  (assert (equal (multiple-value-list (delegate number)) (list number (+ 2000 number) nil)))
  (assert (equal (documentation 'calculate 'function) (documentation *calculate* t)))
  (assert (equal (miricl-debugger:function-signature 'calculate) '(number)))
  (assert (equal (miricl-debugger:definition-source 'calculate)
                 (miricl-debugger:definition-source *calculate*)))
  :values-preserved)

(defvar *arrivals* (make-hash-table))
(defvar *arrival-lock* (miricl-threads:make-lock))

(defun meet (server stage paired)
  (when paired
    (miricl-threads:with-lock-held (*arrival-lock*)
      (pushnew server (gethash stage *arrivals*)))
    (loop repeat 2500
          until (miricl-threads:with-lock-held (*arrival-lock*)
                  (= 2 (length (gethash stage *arrivals*))))
          do (sleep 1/100)
          finally (assert (= 2 (length (gethash stage *arrivals*))))))
  (when (eq stage :removed)
    (assert (eq (fdefinition 'calculate) *calculate*))
    (assert (eq (fdefinition 'delegate) *delegate*)))
  :synchronized)

(defun detached ()
  (loop repeat 500
        when (eq (fdefinition 'disconnect-target) *target*) return :instrumentation-detached
        do (sleep 1/100)
        finally (error "A disconnected editor left a wrapper installed.")))

(defparameter swank-value '(:initial 1))
(defparameter slynk-value '(:initial 2))
(defun swank-test () :before)
(defun slynk-test () :before)
(defgeneric choose (object))
(defmethod choose ((object t)) :ordinary)
(defmethod choose ((object integer)) :integer)
(defmethod choose ((object (eql :express))) :priority)

(defpackage #:editor-profile
  (:use #:cl)
  (:export #:profile-target #:profile-driver))
(in-package #:editor-profile)

(defun profile-target (x)
  (sleep 1/100)
  (values (1+ x) (1- x)))

(defun profile-driver (x)
  (declare (notinline profile-target))
  (profile-target x))
