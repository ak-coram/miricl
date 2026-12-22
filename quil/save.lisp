(in-package #:quil)

;; All systems and the standard gates are now loaded. Leave the guest's
;; build inputs and intermediate FASLs out of the web download.
(dolist (pattern '("/cache/**/*.*" "/deps/**/*.*" "/vendor/**/*.*" "/quil/**/*.*"))
  (dolist (file (directory pattern))
    (when (pathname-name file) (delete-file file))))
(when (probe-file "/__compiler-statistics.json") (delete-file "/__compiler-statistics.json"))

;; QVM may compile new gate functions for programs entered in the editor.
(setq miricl-compiler:*compile-evaluations* t)
(miricl-core:save-image "/quil.wasm" :toplevel #'start)
(values)
