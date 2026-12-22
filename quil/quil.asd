(asdf:defsystem #:quil
  :description "In-browser Quil compilation and simulation"
  :depends-on (#:cl-quil #:qvm)
  :components ((:file "bridge")))
