(defn tally [counts fruit]
  (assoc counts fruit (inc (get counts fruit 0))))

(let [before {:pear 2}
      after  (tally before :pear)]
  [(get before :pear) (get after :pear)])
