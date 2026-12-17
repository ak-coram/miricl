(asdf:defsystem "launcher-program"
  :build-operation "program-op"
  :entry-point "cl-user::launcher-main"
  :components ((:file "launcher-program")))
