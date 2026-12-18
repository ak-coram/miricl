(asdf:defsystem "js-study"
  :class "miricl-asdf:system"
  :defsystem-depends-on ("miricl-asdf" "js-definitions")
  :depends-on ((:feature :js-fixture-enabled "js-selected")
               (:feature (:not :js-fixture-enabled) "missing-project"))
  :js-build-tools (("rolldown" "^1"))
  :serial t
  :npm-depends-on (("widget/client" "^4" :private t) "./widget.mjs")
  :components ((:file "app")))

(asdf:defsystem "js-study/bad"
  :class "miricl-asdf:system"
  :npm-depends-on (("widget/client" "^4" :private :maybe)))
