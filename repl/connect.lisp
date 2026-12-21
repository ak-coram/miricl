;; The client exchanges JSON with this worker's own running Lisp.
(load "/worksheet-lsp.wasm")
(js:call (js:module-export "worksheet" "listen")
         (miricl-lsp:connect (js:module-export "worksheet" "send")))
(setf *print-pretty* t)
(values)
