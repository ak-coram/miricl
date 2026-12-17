(asdf:defsystem "gocl"
  :description "A two-player Go study in Common Lisp and React"
  :serial t
  :components ((:npm-module "react" :version "^19")
               (:npm-module "react-dom/client" :version "^19")
               (:file "model")
               (:file "dom")
               (:file "app")))
