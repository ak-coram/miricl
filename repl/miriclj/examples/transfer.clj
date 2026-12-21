;; Cargo and capacity belong to separate refs. A rejected transfer changes neither.
(defn unload! [hold dock requested]
  (dosync
    (let [moved (min requested @hold (- 12 @dock))]
      (alter hold - moved)
      (alter dock + moved)
      {:moved moved :waiting (- requested moved)})))

(let [hold (ref 10) dock (ref 5)]
  [(unload! hold dock 4) (unload! hold dock 5) [@hold @dock]])
