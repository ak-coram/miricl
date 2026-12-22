(asdf:defsystem "gocl"
  :class "miricl-asdf:system"
  :defsystem-depends-on ("miricl-asdf")
  :description "A two-player Go study in Common Lisp and React"
  :serial t
  :npm-depends-on (("react" "^19") ("react-dom/client" "^19"))
  :components ((:file "model")
               (:file "sgf")
               (:file "react")
               (:file "dom")
               (:file "app")))
