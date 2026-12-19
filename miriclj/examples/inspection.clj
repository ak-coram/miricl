;; The first departure and the next train are the same JS object.
;; Follow the matching labels in the graph, then try changing :start to 0.

(let [train #js {:to "Cegléd" :platform 3}
      board #js {:station "Kőbánya-Kispest"
                 :departures #js [train #js {:to "Szolnok" :platform 5}]
                 :next train}]
  (println "Summary" board)
  (js-pp board :width 48)
  (println "Later departures")
  (js-pretty-print (.-departures board) {:start 1})
  (identical? (.-next board) (aget (.-departures board) 0)))
