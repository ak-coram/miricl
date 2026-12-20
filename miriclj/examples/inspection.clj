;; Build a Clojure report from a live JavaScript departure board.
(let [train #js {:to "Cegléd" :platform 3}
      later #js {:to "Szolnok" :platform 5}
      board #js {:station "Kőbánya-Kispest"
                 :departures #js [train later]
                 :next train}
      destinations (map #(.-to %) (list train later))
      report {:board board :destinations destinations}]

  (println "First destination")
  (pprint destinations :length 1)

  ;; Remove :js false to expand the board while the second name stays lazy.
  (println "Cached view")
  (pprint report :js false :realize false :width 48)

  ;; Follow the matching labels for the first departure and the next train.
  (println "Full view")
  (pprint report :full true :width 72)

  (println "Later departures")
  (js-pprint (.-departures board) {:start 1})
  (identical? (.-next board) (aget (.-departures board) 0)))
