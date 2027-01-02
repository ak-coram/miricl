;;;; Compile the base language for the full editor image.
(in-package #:cl-user)

;; Match the standalone miriel frontend. Restore the inherited settings
;; before compiling the editor and its Elisp libraries.
(progv (list (miricl-compiler::compiler-primitive 10 1 "%SIZE-DEFAULT-POLICY"))
    (list (miricl-compiler::native-size-policy '((declare (optimize (speed 3) (space 0))))
                                              (miricl-compiler::compiler-primitive 52 nil)))
  (build-editor-unit
   (mapcar (lambda (path) (concatenate 'string "/" path ".lisp"))
           '("compatibility/utf8" "miriel/packages" "miriel/reader" "miriel/runtime" "miriel/numbers"
             "miriel/builder" "miriel/lower" "miriel/cl-seq" "miriel/cl-lib"
             "miriel/library-loader" "miriel/eieio"
             "miriel/struct" "miriel/result-types" "miriel/terminal" "miriel/coding" "miriel/ccl"
             "miriel/json" "miriel/json-reader" "miriel/char-table"
             "miriel/case-table" "miriel/category" "miriel/syntax" "miriel/regexp"
             "miriel/completion" "miriel/threads"
             "miriel/process" "miriel/pipe"
             "miriel/interop" "miriel/time" "miriel/session"))))
(values)
