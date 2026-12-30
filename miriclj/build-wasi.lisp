;;;; sbcl --load ~/quicklisp/setup.lisp --script miriclj/build-wasi.lisp [miricl-repl.wasm]
(load (merge-pathnames "../scripts/guest-wasi.lisp" *load-truename*))
(in-package #:miricl)

(defun miriclj-wasi-image (command overlay snapshot)
  (let* ((prompt "user=> ")
         (wasi (guest-wasi-image "miriclj" prompt command overlay))
         (image (alexandria:read-file-into-byte-vector snapshot)))
    (wasm-with-custom-section
     (wasm-with-custom-section wasi "miricl.node-compiler" image)
     "miricl.repl-bridge" (repl-bridge-core-wasm :prompt prompt))))

(let* ((root (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))
       (command (or (first (uiop:command-line-arguments)) (merge-pathnames "miricl-repl.wasm" root)))
       (bytes (miriclj-wasi-image command
                (merge-pathnames "build/miriclj/miriclj.wasm" root)
                (merge-pathnames "build/miriclj/miriclj-image.wasm" root))))
  (write-guest-wasi-image bytes
                          (merge-pathnames "build/miriclj/miriclj-repl.wasm" root)
                          (merge-pathnames "build/miriclj/site/miriclj-repl.wasm" root)))
