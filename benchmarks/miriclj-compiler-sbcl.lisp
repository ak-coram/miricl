;;;; Host setup for compiling the three Clojure forms through module emission.
(require :asdf)
(dolist (system '("mgl-pax-bootstrap" "named-readtables" "alexandria" "misc-extensions"
                  "mt19937" "cl-ppcre" "fset"))
  (asdf:load-asd (truename (format nil "miriclj/quicklisp/~A/~A.asd" system system))))
(asdf:load-asd (truename "miricl.asd"))
(dolist (system '("miricl/cross" "fset" "cl-ppcre")) (asdf:load-system system))

(load "miriclj/packages.lisp")
(sb-ext:add-package-local-nickname :miricl-mop :sb-mop :miriclj)
;; Follow the frontend component order in miriclj/build-bundle.lisp.
(dolist (file '("data" "reader" "builder" "lower" "refs" "async" "string" "regex" "edn"
                "macros" "type-runtime" "type-frontend" "hierarchies" "transients"
                "arrays" "interop" "io"))
  (load (format nil "miriclj/~A.lisp" file)))

;; core.clj normally defines this Var. Lowering its reference needs only its identity.
(miriclj::intern-var "clojure.core/reduce")
