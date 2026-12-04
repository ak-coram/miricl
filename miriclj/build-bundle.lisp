(in-package :cl-user)

(load "/miricl-asdf.wasm")
(load "/dependencies-portable.wasm")

;; Establish packages before the loader reconstructs the sealed block's literals.
;; All DEFUNs retain entries for generated Clojure HIR and named FSet callbacks.
(multiple-value-bind (file warnings failed)
    (compile-file '("/packages.lisp" "/data.lisp" "/reader.lisp" "/builder.lisp"
                    "/lower.lisp" "/refs.lisp" "/async.lisp" "/string.lisp" "/regex.lisp" "/edn.lisp" "/macros.lisp" "/type-runtime.lisp" "/type-frontend.lisp"
                    "/hierarchies.lisp" "/transients.lisp" "/arrays.lisp" "/interop.lisp" "/io.lisp")
                  :block-compile t :output-file "/frontend-portable.wasm")
  (declare (ignore warnings))
  (unless (and file (not failed)) (error "Failed to compile the miriclj frontend."))
  (load file))

(miricl-compiler:compile-native-bundle "/frontend-portable.wasm" "/frontend-native.wasm")

(load "/load-core.lisp")
(miriclj::compile-core-library "/core.clj" "/core-hir.wasm" "/core-native.wasm")

(uiop:combine-fasls '("/dependencies-portable.wasm" "/frontend-portable.wasm" "/core-hir.wasm")
                    "/miriclj-portable.wasm")
(uiop:combine-fasls '("/dependencies-native.wasm" "/frontend-native.wasm" "/core-native.wasm")
                    "/miriclj.wasm")
