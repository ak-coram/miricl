;; A seat moves from the available set to the guest list in one transaction.
(def open-seats (ref #{:A1 :A2}))
(def guest-list (ref {}))

(defn reserve-seat [seat guest]
  (dosync
    (if (contains? @open-seats seat)
      (do (alter open-seats disj seat)
          (alter guest-list assoc seat guest)
          :reserved)
      :already-taken)))

[(reserve-seat :A1 "Ada")
 (reserve-seat :A1 "Grace")
 @guest-list]
