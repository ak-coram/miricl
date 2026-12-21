(asdf:defsystem "ironclad-page"
  :description "Browser benchmarks for the native Ironclad bundle"
  :components ((:static-file "index.html")
               (:static-file "app.mjs")
               (:static-file "worker.mjs")
               (:static-file "runner.lisp")
               (:static-file "upstream-benchmarks.lisp")
               (:static-file "miricl-loader.mjs")
               (:static-file "miricl.wasm.gz")
               (:static-file "ironclad.wasm.gz")
               (:static-file "build.json")
               (:static-file "MIRICL-LICENSE")
               (:static-file "IRONCLAD-LICENSE")))
