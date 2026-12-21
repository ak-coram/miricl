(asdf:defsystem "maxima-repl"
  :description "Maxima browser worksheet"
  :components ((:static-file "index.html")
               (:static-file "worker.mjs")
               (:static-file "examples.mjs")
               (:static-file "support/maxima.mjs")))
