;;;; sbcl --load ~/quicklisp/setup.lisp --script miriel/build-wasi.lisp [miricl-repl.wasm]
(load (merge-pathnames "../scripts/guest-wasi.lisp" *load-truename*))
(in-package #:miricl)

(let* ((root (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))
       (command (or (first (uiop:command-line-arguments)) (merge-pathnames "miricl-repl.wasm" root)))
       (bytes (guest-wasi-image "miriel" "ELISP> " command
                                (merge-pathnames "build/miriel/frontend-wasi.wasm" root))))
  (write-guest-wasi-image bytes
                          (merge-pathnames "build/miriel/miriel-repl.wasm" root)
                          (merge-pathnames "build/miriel/site/miriel-repl.wasm" root)))
