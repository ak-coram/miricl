(asdf:defsystem "todo"
  :description "An offline task list with a CLOS model and browser storage."
  :serial t
  :components ((:file "todo")
               (:static-file "index.html")))
