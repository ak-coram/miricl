(ns batch.defs)
(defn target [x] [:first x])
(defmacro call-target [x] `(target ~x))
(defn ^:redef open-target [] :original)
