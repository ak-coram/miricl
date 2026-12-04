(def trailhead {:position [0 0] :trail [[0 0]]})

;; Each step is a relative move. Keep every position visited.
(defn walk-step [{[x y] :position :as route} [dx dy]]
  (let [point [(+ x dx) (+ y dy)]]
    (-> route
        (assoc :position point)
        (update :trail conj point))))

(:trail (reduce walk-step trailhead [[2 0] [0 1] [-1 0]]))
