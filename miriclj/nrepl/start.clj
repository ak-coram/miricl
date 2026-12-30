;; A loopback bind can suspend while the host selects a port.
(defn- ^:async start-nrepl! [port]
  (let [server (nrepl.server/start-server :port port)]
    (def editor server)
    (:port server)))
