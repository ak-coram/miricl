(in-package :cl-user)
(let ((miricl-compiler:*compile-fasl-initializers* t))
  (asdf:load-system "quil"))
(values)
