;; Emit one reading when a signal crosses the threshold from below.
(defn rising-edges [limit]
  (fn [rf]
    (let [above? (volatile! false)]
      (fn
        ([] (rf))
        ([acc] (rf acc))
        ([acc sample]
         (let [high? (>= sample limit)
               crossed? (and high? (not @above?))]
           (vreset! above? high?)
           (if crossed? (rf acc sample) acc)))))))

(def alarms (comp (mapcat :samples) (filter number?) (rising-edges 10)))
(def packets [{:samples [6 10 14 nil]} {:samples [13 4 12 3 11]}])

;; State spans packets. Each reduction starts a fresh detector.
[(into [] alarms packets)
 (transduce (comp alarms (take 2)) + 0 packets)]
