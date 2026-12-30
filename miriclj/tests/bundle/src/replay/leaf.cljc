(ns replay.leaf)
(replay.app/record! :leaf)
(def value #?(:miriclj 41 :default -1))
(defn add-to [x] (+ value x))
