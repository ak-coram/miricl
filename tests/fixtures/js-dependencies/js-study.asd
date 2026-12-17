(asdf:defsystem "js-study"
  :defsystem-depends-on ("js-definitions")
  :depends-on ((:feature :js-fixture-enabled "js-selected")
               (:feature (:not :js-fixture-enabled) "missing-project"))
  :js-build-tools (("rolldown" "^1"))
  :serial t
  :components ((:npm-module "widget/client" :version "^4")
               (:npm-module "./widget.mjs")
               (:npm-module "excluded" :if-feature (:not :js-fixture-enabled))
               (:file "app")))
