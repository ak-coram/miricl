(in-package :cl-user)

(load "/miricl-asdf.wasm")
(load "/dependencies-native.wasm")

;; Establish packages before the loader reconstructs the sealed block's literals.
;; All DEFUNs retain entries for generated Clojure HIR and named FSet callbacks.
(multiple-value-bind (file warnings failed)
    (compile-file '("/packages.lisp" "/data.lisp" "/diagnostics.lisp" "/reader.lisp" "/builder.lisp"
                    "/lower.lisp" "/refs.lisp" "/async.lisp" "/string.lisp" "/regex.lisp" "/edn.lisp" "/macros.lisp" "/type-runtime.lisp" "/type-frontend.lisp"
                    "/hierarchies.lisp" "/transients.lisp" "/arrays.lisp" "/interop.lisp" "/io.lisp"
                    "/core-info.lisp")
                  :block-compile t :output-file "/frontend-hir.wasm")
  (declare (ignore warnings))
  (unless (and file (not failed)) (error "Failed to compile the miriclj frontend."))
  (load file))

(miricl-compiler:compile-native-bundle "/frontend-hir.wasm" "/frontend-native.wasm")

(load "/load-core.lisp")
(destructuring-bind (direct-linking &rest sources)
    (with-open-file (stream "/build-options.sexp")
      (let ((*read-eval* nil)) (read stream)))
  (let ((miriclj::*building-core-library* t))
    (miriclj:compile-library "/core.clj" "/core-hir.wasm" :native "/core-native.wasm"
                             :direct-linking direct-linking))
  (when sources
    (miriclj:compile-library sources "/application-hir.wasm" :native "/application-native.wasm"
                             :direct-linking direct-linking))
  ;; Both terminal hosts use this driver. Its initializers resolve Vars in
  ;; the namespace established by the core and any application sources.
  (multiple-value-bind (file warnings failed)
      (compile-file "/wasi-repl.lisp" :block-compile t :output-file "/terminal-hir.wasm")
    (declare (ignore warnings))
    (unless (and file (not failed)) (error "Failed to compile the miriclj terminal."))
    (miricl-compiler:compile-native-bundle file "/terminal-native.wasm"))
  (uiop:combine-fasls (append '("/dependencies-native.wasm" "/frontend-native.wasm" "/core-native.wasm")
                              (when sources '("/application-native.wasm"))
                              '("/terminal-native.wasm"))
                      "/miriclj.wasm"))
