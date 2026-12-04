(defprotocol Window
  (covers? [window tick])
  (width [window]))

;; Treat a half-open interval as a predicate when filtering event times.
(deftype Interval [lo hi]
  Window
  (covers? [_ tick] (and (<= lo tick) (< tick hi)))
  (width [_] (- hi lo))
  clojure.lang.IFn
  (invoke [this tick] (covers? this tick))
  (applyTo [this args] (this (first args))))

(let [shift (->Interval 8 16)]
  [(width shift) (into [] (filter shift) [7 8 12 15 16 19])])
