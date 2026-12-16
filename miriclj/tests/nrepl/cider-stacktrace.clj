(ns cider.diagnostic)
(defn problem [x]
  (throw (ex-info "outer failure" {:x x} (ex-info "inner failure" {}))))
(defn caller [x]
  (inc (problem x)))
(caller 42)
