(js:call (js:module-export "worksheet" "listen")
         (miricl-lsp:connect (js:module-export "worksheet" "send")))
(values)
