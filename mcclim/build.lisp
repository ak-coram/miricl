;;; Set up the guest loader after the compatibility files have loaded.
(in-package #:cl-user)

(defparameter *mcclim-original-load* (symbol-function 'load))
(defvar *mcclim-top-form* nil)

(defun trace-mcclim-dynamic-vars ()
  (let ((*package* *package*))
    (with-open-file (stream "/mcclim/Silex/system/dynamic-vars.lisp")
      (loop for form = (read stream nil :eof) until (eq form :eof) do
        (let ((*print-length* 3) (*print-level* 3))
          (format t "~&Source form: ~S~%" form))
        (setq *mcclim-top-form* form)
        (eval form)))))

(defun configure-mcclim-build (trace-source-p trace-methods-p)
  (asdf:initialize-source-registry
   '(:source-registry (:tree "/mcclim/") (:tree "/deps/") (:tree "/port/backend/")
     :ignore-inherited-configuration))
  (asdf:initialize-output-translations
   '(:output-translations (t "/cache/") :ignore-inherited-configuration))
  ;; The host collects the FASLs in load order from this progress message.
  (miricl:with-unlocked-packages (:cl)
    (setf (symbol-function 'load)
          (lambda (file &rest args)
            (format t "~&Loading ~A~%" file)
            (finish-output)
            (handler-bind
                ((unbound-variable
                   (lambda (c) (format t "~&Unbound: ~S in ~A~%" (cell-error-name c) file)))
                 (undefined-function
                   (lambda (c) (format t "~&Undefined: ~S in ~A~%" (cell-error-name c) file))))
              (if (and trace-source-p (search "/system/dynamic-vars.wasm" (namestring file)))
                  (trace-mcclim-dynamic-vars)
                  (apply *mcclim-original-load* file args))))))
  (when trace-methods-p
    (defmethod add-method :around ((gf standard-generic-function) (method standard-method))
      (handler-bind
          ((error
             (lambda (condition)
               (let ((*print-readably* nil) (*print-length* 12) (*print-level* 3))
                 (format t "~&ADD-METHOD ~S: ~S; GF ~S; method ~S; specializers ~S~%"
                         (miricl-mop:generic-function-name gf) (type-of condition)
                         (miricl-mop:generic-function-lambda-list gf)
                         (miricl-mop:method-lambda-list method)
                         (miricl-mop:method-specializers method))))))
        (call-next-method))))
  (values))
(values)
