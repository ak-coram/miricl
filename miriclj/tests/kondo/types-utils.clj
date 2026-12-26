(ns clj-kondo.impl.types.utils)
(defn update-vals [m f] (reduce-kv (fn [acc k v] (assoc acc k (f v))) {} m))
