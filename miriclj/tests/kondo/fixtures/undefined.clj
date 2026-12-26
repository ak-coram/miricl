(ns probe.undefined
  (:refer-clojure :exclude [select-keys])
  (:require [sample.provider :as p :refer [absent-ref]]
            [sample.live :as live]
            [clojure.core :as core]))
["😀" (missing-top 1)]
(defn nested [arg] (+ 1 (missing-nested arg)))
(map missing-callback [1])
(let [in-progress (in-progress)] in-progress)
(if-let [inside identity] (inside 1) (inside 2))
(defn premature [] (too-late))
(defn too-late [] true)
(select-keys {})
#_{:clj-kondo/ignore [:unresolved-symbol]} (repeated)
(repeated 1)
(repeated 2)
(p/missing)
(absent-ref)
(live/not-installed)
(core/missing)
(probe.undefined/missing)
