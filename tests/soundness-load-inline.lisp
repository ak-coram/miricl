(defpackage :soundness-load-inline (:use :cl))
(in-package :soundness-load-inline)

;; The argument supplies NIL and queues an interrupt. The callee must
;; service it before reading the dynamically bound value.
(defvar *snapshot*)
(defun read-state (&key (item :missing present))
  (values *snapshot* item present))
(defun observe (arm)
  (read-state :item (funcall arm)))

(let ((*snapshot* :initial) (armed 0) (delivered 0))
  (flet ((queue ()
           (incf armed)
           (miricl-threads:without-interrupts
             (miricl-threads:interrupt-thread
              (miricl-threads:current-thread)
              (lambda ()
                (incf delivered)
                (setq *snapshot* :changed)
                (values :interrupt :extra))))
           (values nil :ignored)))
    (destructuring-bind (state item present) (multiple-value-list (observe #'queue))
      (miricl-threads:thread-yield)
      (assert (= 1 armed delivered))
      (assert (and (eq state :changed) (null item) present)))))

;; NOTINLINE and independent evaluations must see the current definition.
;; A string stream neither inherits the outer file nor names a file of its own.
(defun live () :old)
(defun out-of-line () (declare (notinline live)) (live))
(eval '(defun evaluated () (live)))
(with-input-from-string (stream "(defun nested () (live))
                                  (defun from-stream () :old)
                                  (defun in-stream () (from-stream))")
  (load stream))
(let ((original (fdefinition 'live))
      (stream-original (fdefinition 'from-stream))
      (compiled (compile nil '(lambda () (live)))))
  (unwind-protect
       (progn
         (setf (fdefinition 'live) (lambda () :new)
               (fdefinition 'from-stream) (lambda () :updated))
         (assert (eq (out-of-line) :new))
         (assert (eq (evaluated) :new))
         (assert (eq (funcall compiled) :new))
         (assert (eq (nested) :new))
         (assert (eq (in-stream) :updated)))
    (setf (fdefinition 'live) original
          (fdefinition 'from-stream) stream-original)))
