;;;; Loaded through miriclj/load-library by the WASI terminal test.
(in-package :miriclj)
(load (merge-pathnames "packaged.lisp" *load-truename*))

;; The frontend, Clojure core and its collection library arrive as Wasm
;; workers. New definitions at this prompt run on the HIR interpreter.
(assert (plusp (or (miricl-compiler::compiler-primitive 26 #'eval-source) 0)))
(check-packaged-core-worker)
(check-packaged-fset-map)
(let* ((closure (eval-source "(fn [x] (inc x))"))
       (worker (cdr (assoc 1 (clj-function-fixed closure)))))
  (assert (and worker (zerop (or (miricl-compiler::compiler-primitive 26 worker) 0))))
  (assert (eql 42 (invoke-value closure 41))))
(write-line "Precompiled Clojure and interpreted input passed.")
