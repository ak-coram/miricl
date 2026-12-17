(asdf:defsystem "launcher-js"
  :serial t
  :components ((:npm-module "./local module.mjs")
               (:file "launcher-js")))
