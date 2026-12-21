(asdf:defsystem "clysm-page"
  :description "Clysm REPL with browser-time Common Lisp bootstrap"
  :components ((:static-file "index.html")
               (:static-file "worker.mjs")
               (:static-file "bootstrap.lisp")
               (:static-file "miricl-loader.mjs")
               (:static-file "miricl.wasm.gz")
               (:static-file "LICENSE")))
