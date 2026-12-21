(asdf:defsystem "miriclj-repl"
  :description "Clojure browser REPL"
  :defsystem-depends-on ("miricl-asdf")
  :class "miricl-asdf:system"
  :depends-on ("worksheet")
  :npm-depends-on (("@codemirror/legacy-modes/mode/clojure" "6.5.5"))
  :components ((:module "miriclj"
                :components ((:static-file "index.html")
                             (:static-file "client.mjs")
                             (:static-file "examples.mjs")))))
