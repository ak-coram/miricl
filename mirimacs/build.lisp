;;;; Run in the precompiled miricl VM with the final target already selected.
(in-package #:cl-user)
(setq miricl-compiler:*compile-evaluations* nil)
(defun build-editor-unit (files)
  (multiple-value-bind (hir warnings failed)
      (compile-file files :block-compile t :output-file "/mirimacs/unit-hir.wasm")
    (declare (ignore warnings))
    (unless (and hir (not failed)) (error "Failed to compile ~S" files))
    (miricl-compiler:compile-native-bundle hir "/mirimacs/unit.wasm")
    (delete-file hir))
  (load "/mirimacs/unit.wasm")
  (delete-file "/mirimacs/unit.wasm")
  (mapc #'delete-file files)
  (values))

;; Keep the debugger's DEBUG 3 submission interface out of the native block.
(build-editor-unit
 (mapcar (lambda (path) (concatenate 'string "/" path ".lisp"))
         '("compatibility/utf8" "miriel/packages" "miriel/reader" "miriel/runtime" "miriel/numbers"
           "miriel/builder" "miriel/lower" "miriel/library-loader" "miriel/eieio"
           "miriel/struct" "miriel/terminal" "miriel/coding" "miriel/char-table"
           "miriel/case-table" "miriel/category" "miriel/syntax" "miriel/regexp"
           "miriel/completion" "miriel/threads"
           "miriel/process" "miriel/pipe"
           "miriel/interop" "miriel/time")))
(build-editor-unit '("/miriel/session.lisp"))
(values)
