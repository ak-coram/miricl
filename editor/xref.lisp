(in-package #:miricl-editor)
(setf *call-with-references* #'miricl-reference-index:call-with-references)

(in-package #+miricl-swank-build #:swank/backend
            #+miricl-slynk-build #:slynk-backend)

(defimplementation find-source-location (object)
  (converting-errors-to-error-location
    (miricl-location
     (miricl-debugger:definition-source
      (if (or (functionp object) (typep object 'class) (typep object 'method)
              (miricl-reference-index:function-name-p object))
          object (class-of object))))))

(defimplementation find-definitions (name)
  (let ((result nil))
    (flet ((record (description source)
             (push (list description (miricl-location source)) result)))
      (when (symbolp name)
        (let ((site (miricl-debugger:definition-source name :variable)))
          (when (or site (boundp name)) (record (list 'defvar name) site)))
        (when (find-class name nil)
          (record (list 'defclass name) (miricl-debugger:definition-source name :class))))
      (when (and (miricl-reference-index:function-name-p name) (fboundp name))
        (let ((operator (cond ((and (symbolp name) (macro-function name)) 'defmacro)
                              ((typep (fdefinition name) 'generic-function) 'defgeneric)
                              (t 'defun))))
          (record (list operator name) (miricl-debugger:definition-source name))
          (dolist (method (miricl-reference-index:methods name))
            (record (miricl-reference-index:method-description method) (miricl-debugger:definition-source method)))))
      (nreverse result))))

(defun miricl-references (kind name)
  (loop for (description site) in (miricl-reference-index:definition-index kind name #'miricl-editor::source-buffer)
        collect (list description (miricl-location site))))

(defimplementation who-calls (function-name) (miricl-references :call function-name))
(defimplementation calls-who (function-name) (miricl-references :callees function-name))
(defimplementation list-callers (function-name) (who-calls function-name))
(defimplementation list-callees (function-name) (calls-who function-name))
(defimplementation who-references (variable-name) (miricl-references :read variable-name))
(defimplementation who-binds (variable-name) (miricl-references :bind variable-name))
(defimplementation who-sets (variable-name) (miricl-references :set variable-name))
(defimplementation who-macroexpands (macro-name) (miricl-references :macro macro-name))

(defimplementation who-specializes (class-name)
  (let ((class (find-class class-name nil))
        (result (miricl-references :specialize class-name)))
    ;; Methods from ordinary LOADs have definition anchors even if no editor
    ;; was present to collect positions for individual specializers.
    (when class
      (dolist (method (miricl-mop:specializer-direct-methods class))
        (let ((description (miricl-reference-index:method-description method)))
          (unless (assoc description result :test #'equal)
            (push (list description (find-source-location method)) result)))))
    result))
