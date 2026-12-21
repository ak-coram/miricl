(asdf:defsystem "lem-page"
  :description "LEM browser frontend for the initialized editor image"
  :components ((:static-file "index.html")
               (:static-file "app.mjs")
               (:static-file "miricl-loader.mjs")
               (:static-file "miricl-lem.wasm.gz")
               (:static-file "LICENSE")))
