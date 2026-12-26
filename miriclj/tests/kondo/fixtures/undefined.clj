(ns probe.undefined
  (:refer-clojure :exclude [select-keys])
  (:require [sample.provider :as p :refer [absent-ref absent-value]]
            [sample.live :as live]
            [clojure.core :as core :refer [inc]]))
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
(let [x 1] (asdasda sdasdasds x))
(let [x 1] (+ missing-number x))
(let [x 1] (unknown-head (unknown-inner x missing-inner-value)))
missing-standalone
(defn add-pair [a b] (+ a b))
(add-pair 1 missing-argument)
(let [before after after before] after)
(if-let [only-here true] only-here only-here)
(def premature-value later-value)
(def later-value 1)
["😀" missing-vector {:value missing-map} #{missing-set}]
[p/missing-value absent-value live/absent-value core/absent-value probe.undefined/missing-value]
#js {:key missing-js-value}
(js/console.log missing-js-argument)
#(% missing-anon-argument)
(inc missing-referred-argument)
(.log js/console missing-method-argument)
(. missing-receiver log missing-dot-argument)
(. js/console (log missing-list-argument))
(Exception. missing-message)
(new js/Date missing-constructor-argument)
