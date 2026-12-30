(asdf:defsystem "miriel-repl"
  :description "Emacs Lisp browser REPL"
  :defsystem-depends-on ("miricl-asdf")
  :class "miricl-asdf:system"
  :depends-on ("worksheet")
  :components ((:module "miriel"
                :components ((:static-file "index.html")
                             (:static-file "client.mjs")
                             (:static-file "examples.mjs")
                             (:static-file "syntax.mjs")))))
