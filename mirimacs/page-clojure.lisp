;;;; CONNECT starts a dispatcher thread, so the host must enter asynchronously.
(miriclj::install-var "mirimacs.internal" "page-lsp"
  (lambda () (js:callback #'miricl-lsp:connect :async t)))
