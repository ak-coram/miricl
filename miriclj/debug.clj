(defn inspect-fruit [fruit]
  (throw (ex-info "Unknown fruit" {:fruit fruit})))

(inspect-fruit :plum)
