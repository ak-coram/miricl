;;;; POLICY-COND uses CLtL2 OPTIMIZE introspection, which is unavailable
;;;; on miricl. Build its client with checks enabled throughout.
(in-package #:policy-cond)
(defun declaration-information (name &optional environment)
  (declare (ignore environment))
  (ecase name
    (optimize '((safety 3) (debug 1) (speed 1) (space 2) (compilation-speed 1)))))
