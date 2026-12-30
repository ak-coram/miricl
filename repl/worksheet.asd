(asdf:defsystem "worksheet"
  :description "Shared browser worksheet and editor"
  :defsystem-depends-on ("miricl-asdf")
  :class "miricl-asdf:system"
  :npm-depends-on (("codemirror" "6.0.2")
                   ("@codemirror/commands" "6.11.2")
                   ("@codemirror/view" "6.44.5")
                   ("@codemirror/state" "6.7.6")
                   ("@codemirror/language" "6.13.1")
                   ("@codemirror/autocomplete" "6.20.4")
                   ("@codemirror/lsp-client" "6.3.2")
                   ("@lezer/highlight" "1.2.5")
                   ("chess.js" "1.4.0"))
  :js-build-tools (("rolldown" "1.6.0"))
  :components ((:static-file "indentation.mjs")
               (:static-file "structure.mjs")
               (:file "worksheet")))
