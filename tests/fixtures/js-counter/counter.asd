(asdf:defsystem "counter"
  :class "miricl-asdf:system"
  :serial t
  :npm-depends-on (("react" "^19") ("react-dom/client" "^19"))
  :components ((:file "counter")))
