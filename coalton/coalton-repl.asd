(asdf:defsystem "coalton-repl"
  :description "Common Lisp and Coalton browser worksheet"
  :components ((:static-file "index.html")
               (:static-file "worker.mjs")
               (:static-file "startup.lisp")
               (:static-file "examples.mjs")
               (:static-file "client.mjs")
               (:static-file "package.mjs")
               (:static-file "support/coalton.mjs")
               (:static-file "support/repl-debugger.mjs")))
