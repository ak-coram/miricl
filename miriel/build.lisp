;;;; Run in the plain, precompiled miricl image. Elisp compilation itself
;;;; always uses the guest HIR frontend.
(in-package #:cl-user)
(setq miricl-compiler:*compile-evaluations* nil)
(let* ((terminal (if (eq (miricl:build-target) :wasi) '("wasi-repl") '("interop" "session")))
       (files (cons "/compatibility/utf8.lisp"
                    (mapcar (lambda (unit) (concatenate 'string "/miriel/" unit ".lisp"))
                      (append '("packages" "reader" "runtime" "numbers" "builder" "lower"
                                "cl-seq" "cl-lib" "library-loader" "eieio" "struct" "result-types" "terminal"
                                "coding" "ccl" "json" "json-reader"
                                "char-table" "case-table" "category" "syntax" "regexp"
                                "completion" "threads" "process" "pipe" "time") terminal)))))
  ;; The implementation is compiled once. Keep the enclosing compiler's
  ;; policy for Elisp, including code compiled after restoring the image.
  (multiple-value-bind (hir warnings failed)
      (progv (list (miricl-compiler::compiler-primitive 10 1 "%SIZE-DEFAULT-POLICY"))
          (list (miricl-compiler::native-size-policy '((declare (optimize (speed 3) (space 0))))
                                                    (miricl-compiler::compiler-primitive 52 nil)))
        (compile-file files :block-compile t :output-file "/miriel/frontend-hir.wasm"))
    (declare (ignore warnings))
    (unless (and hir (not failed)) (error "Failed to compile the miriel frontend."))
    (miricl-compiler:compile-native-bundle hir "/miriel/frontend.wasm")
    (delete-file hir))
  (mapc #'delete-file files))
(values)
