;; A private host connection to the same dispatcher used by the editor.
;; Source files arrive as LSP documents, never as forms to load or evaluate.
(progn
  (js:define-import miricl::lint-sender ("miriclLint" "sender") () :value)
  (js:define-import miricl::lint-listen ("miriclLint" "listen") (:value) :void)
  (miricl::lint-listen (miricl-lsp:connect (miricl::lint-sender)))
  (values))
