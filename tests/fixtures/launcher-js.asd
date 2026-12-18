(asdf:defsystem "launcher-js"
  :class "miricl-asdf:system"
  :build-operation "program-op"
  :entry-point "cl-user::js-entry"
  :serial t
  :npm-depends-on (("./local module.mjs" :private t))
  :components ((:static-file "assets/settings.bin")
               (:file "launcher-js")))

(asdf:defsystem "launcher-js/other"
  :class "miricl-asdf:system"
  :npm-depends-on ("./local module.mjs"))
