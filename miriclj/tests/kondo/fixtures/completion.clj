(ns sample.completion
  (:refer-clojure :exclude [select-keys])
  (:require [sample.work :as w :refer [probe-one]]
            [sample.waiting :refer [deferred-var]]
            [clojure.core :as c]))
["😀" (w/probe-call 1)]
(c/map w/probe-map [1])
(reduce w/probe-reduce [1])
(let [map identity] (map w/probe-shadow [1]))
probe-selected
deferred-edit
(let [probe-one (fn [x y] [x y])
      probe-not-yet probe-edit]
  (probe-local 1))
(let [{:keys [probe-option]} {}] probe-destructured)
(if-let [probe-then true] probe-inside probe-outside)
(for [x [] :when x] x)
select-edit
clojure.core/select-edit
(let [probe-early 1] probe-incomplete
