;;;; Install the terminal save operation once in the launcher image.
(progn
  (defvar miriclj::*launcher-argument-binding* nil)
  (miriclj::install-extension "miriclj/save-image" '((path))
    "Save the current session to a file that the miriclj launcher can reopen."
    (lambda (&rest args)
      (unless (= (length args) 1) (miriclj::raise-clj :arity "save-image takes one filename"))
      (let ((path (first args)) (binding miriclj::*launcher-argument-binding*))
        (unless (and (stringp path) (plusp (length path)) (not (find (code-char 0) path)))
          (miriclj::raise-clj :argument "save-image expects a nonempty guest filename"))
        ;; Keep -r arguments in this process only. User Vars holding copies
        ;; of the arguments remain part of the application state.
        (let ((previous (cdr binding)))
          (handler-case
              (unwind-protect
                   (progn
                     (when binding (setf (cdr binding) nil))
                     (miricl-core:save-image path)
                     t)
                (when binding (setf (cdr binding) previous)))
            (miriclj:clj-error (condition) (error condition))
            (error (condition) (miriclj::raise-clj :io "Cannot save ~A: ~A" path condition)))))))
  (values))
