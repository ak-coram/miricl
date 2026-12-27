(in-package #:miricl-core)

(defun define-hash-table-test (name predicate hash-function)
  "Register PREDICATE and HASH-FUNCTION under NAME for future hash tables.
The unary hash must return a stable nonnegative fixnum and agree on keys
equivalent under the binary predicate. Tables capture both functions when
created, and an explicit :HASH-FUNCTION overrides the registered hash."
  (miricl::%%hash-register-test name predicate hash-function))

(defvar *image-toplevel* (list nil))

(miricl-js:define-import %write-image ("miriclCore" "saveImage") (:string) :string)

(defun save-image (filename &key toplevel)
  "Save the current image to FILENAME. Run the optional function TOPLEVEL after restore."
  (when (miricl-threads::%thread 24)
    (error "Cannot save an image while a continuation prompt is active."))
  (unless (miricl-js:available-p)
    (error "Saving a Miricl image requires the JavaScript host."))
  (let ((path (merge-pathnames filename))
        (function (cond ((not toplevel) nil)
                        ((symbolp toplevel) (fdefinition toplevel))
                        ((functionp toplevel) toplevel)
                        (t (error 'type-error :datum toplevel :expected-type '(or symbol function)))))
        (previous (car *image-toplevel*)))
    (unwind-protect
        (progn
          (setf (car *image-toplevel*) function)
          (let ((message (%write-image (namestring path))))
            (unless (zerop (length message)) (error "~A" message)))
          path)
      (setf (car *image-toplevel*) previous))))

(defun %restart-image ()
  ;; Scheduler state belongs to this process. Build the public main thread
  ;; against the restored class and slot definitions.
  (miricl-threads::%thread 2 (miricl-threads::%thread 0)
    (miricl-threads::%new-thread (miricl-threads::%thread 0) "Main thread"))
  (miricl-bundle::restore-graphs)
  (let ((function (car *image-toplevel*)))
    (setf (car *image-toplevel*) nil)
    (when function (funcall function)))
  (values))
