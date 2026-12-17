(load "miricl-asdf.wasm")
(ql:quickload :local-example)
(assert (= 42 (ql-example:answer)))
(format t "~&Quicklisp loaded both systems.~%")
