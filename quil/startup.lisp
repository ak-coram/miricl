(in-package :cl-user)
(load "/miricl-asdf.wasm")
(delete-file "/miricl-asdf.wasm")
(setq miricl-compiler:*compile-evaluations* nil)

;; QVM proclaims different global optimization settings in wavefunction
;; and compile-gate. Start each file with the browser policy, allowing its
;; own proclamations without imposing them on subsequent files.
(defun compile-qvm-file (compile)
  (proclaim '(optimize (safety 3) (debug 1) (speed 1) (space 2) (compilation-speed 1)))
  (funcall compile))

(asdf:initialize-source-registry
 '(:source-registry (:tree "/deps/") (:directory "/vendor/quilc/")
   (:directory "/vendor/qvm/") (:directory "/quil/") :ignore-inherited-configuration))
(asdf:initialize-output-translations
 '(:output-translations (t "/cache/") :ignore-inherited-configuration))
(dolist (path '("/deps/queues/queues.asd"
                "/deps/queues/queues.priority-queue.asd"
                "/vendor/quilc/cl-quil.asd" "/vendor/qvm/qvm.asd"
                "/quil/quil.asd"))
  (asdf:load-asd path))
(values)
