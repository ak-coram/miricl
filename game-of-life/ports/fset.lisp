;; Appended to a private copy of FSet's portable port.lisp.
#+miricl
(progn
  (defun make-lock (&optional name)
    (miricl-threads:make-lock :name (string name)))
  (defmacro with-lock ((lock &key (wait? t)) &body body)
    (let ((value (gensym "LOCK")))
      `(let ((,value ,lock))
         (when (miricl-threads:acquire-lock ,value :wait ,wait?)
           (unwind-protect (progn ,@body)
             (miricl-threads:release-lock ,value))))))
  (defmacro read-memory-barrier () nil)
  (defmacro write-memory-barrier () nil))
