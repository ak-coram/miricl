(asdf:defsystem "launcher-using-js"
  :class "miricl-asdf:system"
  :defsystem-depends-on ("launcher-js")
  :components ((:file "launcher-using-js" :if-feature :launcher-answer)))

(asdf:defsystem "launcher-using-js/missing"
  :class "miricl-asdf:system"
  :defsystem-depends-on ("launcher-js")
  :npm-depends-on ("./missing.mjs"))
