(asdf:defsystem "acl2-repl"
  :description "ACL2 browser worksheet"
  :components ((:static-file "index.html")
               (:static-file "worker.mjs")
               (:static-file "examples.mjs")
               (:static-file "package.mjs")
               (:static-file "support/acl2.mjs")
               (:static-file "support/acl2-books.mjs")
               (:static-file "support/dev-filesystem.mjs")
               (:static-file "support/filesystem-archive.mjs")))
