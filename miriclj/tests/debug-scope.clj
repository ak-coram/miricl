(ns debug-scope (:require [clojure.core :as c]))

(def observations (atom []))

(defn inspect-price [item steps]
  (loop [left steps]
    (if (zero? left)
      (throw (ex-info "Outside the debug expression" item))
      ^{:miriclj/debug true}
      (if (:missing item)
        (let [item (assoc item :quantity left)
              deferred (lazy-seq (swap! observations conj :realized) (list item))]
          (throw (ex-info "Inside the debug expression" item)))
        (recur (dec left))))))

(ns user)
