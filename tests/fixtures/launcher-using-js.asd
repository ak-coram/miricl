(asdf:defsystem "launcher-using-js"
  :defsystem-depends-on ("launcher-js")
  :components ((:file "launcher-using-js" :if-feature :launcher-answer)))

(asdf:defsystem "launcher-using-js/missing"
  :defsystem-depends-on ("launcher-js")
  :components ((:npm-module "./missing.mjs" :if-feature :launcher-answer)))
