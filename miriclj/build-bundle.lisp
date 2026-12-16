(in-package :cl-user)

(load "/miricl-asdf.wasm")
(load "/dependencies-portable.wasm")

;; Establish packages before the loader reconstructs the sealed block's literals.
;; All DEFUNs retain entries for generated Clojure HIR and named FSet callbacks.
(multiple-value-bind (file warnings failed)
    (compile-file '("/packages.lisp" "/data.lisp" "/diagnostics.lisp" "/reader.lisp" "/builder.lisp"
                    "/lower.lisp" "/refs.lisp" "/async.lisp" "/string.lisp" "/regex.lisp" "/edn.lisp" "/macros.lisp" "/type-runtime.lisp" "/type-frontend.lisp"
                    "/hierarchies.lisp" "/transients.lisp" "/arrays.lisp" "/interop.lisp" "/io.lisp")
                  :block-compile t :output-file "/frontend-portable.wasm")
  (declare (ignore warnings))
  (unless (and file (not failed)) (error "Failed to compile the miriclj frontend."))
  (load file))

(miricl-compiler:compile-native-bundle "/frontend-portable.wasm" "/frontend-native.wasm")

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
  (uiop:combine-fasls (append '("/dependencies-portable.wasm" "/frontend-portable.wasm" "/core-hir.wasm")
                              (when sources '("/application-hir.wasm")))
                      "/miriclj-portable.wasm")
  (uiop:combine-fasls (append '("/dependencies-native.wasm" "/frontend-native.wasm" "/core-native.wasm")
                              (when sources '("/application-native.wasm")))
                      "/miriclj.wasm"))
