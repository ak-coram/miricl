(asdf:defsystem "mcclim-page"
  :description "McCLIM browser frontend for the examples image"
  :components ((:static-file "index.html")
               (:static-file "app.mjs")
               (:static-file "startup.lisp")
               (:static-file "miricl-loader.mjs")
               (:static-file "miricl-mcclim.wasm.gz")
               (:static-file "LICENSE")))
