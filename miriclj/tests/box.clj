(defprotocol Labelled
  (label [x]))

(deftype Box [value]
  Labelled
  (label [_] :box)
  clojure.lang.ILookup
  (valAt [_ k] (if (= k :value) value nil))
  (valAt [_ k missing] (if (= k :value) value missing))
  clojure.lang.IFn
  (invoke [_ k] (if (= k :value) value nil))
  (applyTo [this args] (this (first args))))

(let [b (->Box 42)]
  [(label b) (get b :value) (get b :other :missing)
   (:value b) (b :value) (apply b [:value])])
