(asdf:defsystem "js-remote"
  :class "miricl-asdf:system"
  :js-build-tools (("rolldown" ">=1.0.0"))
  :npm-depends-on ("tick-source"))
