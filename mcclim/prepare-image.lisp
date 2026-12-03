(in-package #:mcclim-browser)

;; The port and mirror locks run on every drawing path. Compile their Lisp
;; implementations into this application image alongside the native backend.
(dolist (name '(miricl-threads::%thread miricl-threads:current-thread
                miricl-threads::%deadline miricl-threads::%remaining
                miricl-threads:lockp miricl-threads:recursive-lock-p
                miricl-threads::%acquire-lock miricl-threads::%release-lock
                miricl-threads:acquire-lock miricl-threads:release-lock
                miricl-threads:acquire-recursive-lock miricl-threads:release-recursive-lock))
  (multiple-value-bind (source closurep)
      (function-lambda-expression (symbol-function name))
    (when (and source (not closurep))
      (setf (symbol-function name) (miricl-compiler:compile-native source)))))
(values)
