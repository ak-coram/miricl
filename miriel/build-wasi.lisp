;;;; sbcl --load ~/quicklisp/setup.lisp --script miriel/build-wasi.lisp [miricl-repl.wasm]
(load (merge-pathnames "../scripts/guest-wasi.lisp" *load-truename*))
(in-package #:miricl)

(defun miriel-wasi-files (root)
  ;; The same inputs consumed by el-bootstrap-runtime in the JS image,
  ;; plus the library loaded lazily by (require 'eieio).
  (loop for path in
    (append '("target.el" "boot.el" "cl-generic.el" "struct.el" "collections.el" "eieio.el"
              "upstream/lisp/subr.el")
            (loop for library in '("cl-lib" "macroexp" "cl-extra" "cl-macs" "cl-seq"
                                   "cl-preloaded" "pcase" "seq" "map")
                  collect (format nil "upstream/lisp/emacs-lisp/~A.el" library)))
    for file = (concatenate 'string "miriel/" path)
    collect (cons (concatenate 'string "/" file)
                  (alexandria:read-file-into-byte-vector (merge-pathnames file root)))))

(let* ((root (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*)))
       (command (or (first (uiop:command-line-arguments)) (merge-pathnames "miricl-repl.wasm" root)))
       (bytes (guest-wasi-image "miriel" "ELISP> " command
                                (merge-pathnames "build/miriel/frontend-wasi.wasm" root)
                                :files (miriel-wasi-files root))))
  (write-guest-wasi-image bytes
                          (merge-pathnames "build/miriel/miriel-repl.wasm" root)
                          (merge-pathnames "build/miriel/site/miriel-repl.wasm" root)))
