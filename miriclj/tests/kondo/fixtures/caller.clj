(ns sample.caller
  (:require [sample.provider :as p :refer [fetch]]
            [sample.recorded :as r]
            [sample.live :as live]
            [sample.other :as other]))
(p/fetch 1)
(fetch 1)
(sample.provider/hidden)
(let [fetch identity] (fetch 1))
(r/collect)
(r/collect 1 2 3)
(live/by-value)
(other/later)
#_{:clj-kondo/ignore [:invalid-arity]} (p/fetch)
