(asdf:defsystem "fricas-repl"
  :description "FriCAS browser worksheet"
  :components ((:static-file "index.html")
               (:static-file "worker.mjs")
               (:static-file "examples.mjs")
               (:static-file "support/fricas.mjs")
               (:static-file "support/filesystem-archive.mjs")
               (:static-file "support/mounted-filesystem.mjs")))
