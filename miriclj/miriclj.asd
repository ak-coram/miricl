(asdf:defsystem "miriclj"
  :description "Libraries for the miriclj Clojure REPL"
  :depends-on ("fset" "cl-ppcre")
  :build-operation "monolithic-compile-bundle-op"
  :build-pathname #P"build/miriclj-libraries.wasm")
