(asdf:defsystem "miricl-repl"
  :description "Common Lisp browser REPL"
  :defsystem-depends-on ("miricl-asdf")
  :class "miricl-asdf:system"
  :depends-on ("worksheet")
  :npm-depends-on (("@codemirror/legacy-modes/mode/commonlisp" "6.5.5"))
  :components ((:module "miricl"
                :components ((:static-file "index.html")
                             (:static-file "client.mjs")
                             (:static-file "indentation.mjs")
                             (:static-file "examples.mjs")))))
