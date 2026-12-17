(miriclj/load-library "/miriclj-nrepl.wasm")
(def editor (nrepl.server/start-server :port @PORT@))
