;; Instrument a pipeline without running the traced expressions twice.
(defmacro trace-step [log expr]
  `(let [value# ~expr]
     (swap! ~log conj ['~expr value#])
     value#))

(let [log (atom [])
      stock (atom 3)
      left (trace-step log (swap! stock dec))
      price (trace-step log (* left 7))]
  {:price price :stock @stock :steps @log})
