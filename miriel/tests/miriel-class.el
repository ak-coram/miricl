;;; Autoload target for eieio-autoload.el.  -*- lexical-binding: t; -*-
(push 'load miriel-class-events)
(defclass miriel-pending (miriel-base) ((added :initform 25)))
(cl-defmethod make-instance ((class (subclass miriel-pending)) &rest args)
  (push 'constructor miriel-class-events)
  (cl-call-next-method))
