;; Return the expression the caller wrote alongside the value it produces.
(defmacro observe [expr]
  `['~expr ~expr])

;; The quoted copy records the swap. Only the other copy increments the atom.
(let [counter (atom 6)
      observation (observe (swap! counter inc))]
  [observation @counter])
