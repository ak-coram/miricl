(when (miriclj::find-var "sample.provider/must-not-run")
  (error "Linting a required namespace evaluated its file."))
(values)
