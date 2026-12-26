(let ((miriclj::*current-namespace* "user"))
  (with-open-file (input "/value-macro.clj")
    (miriclj:eval-source (miriclj::input-contents input) :file "/value-macro.clj")))
(values)
