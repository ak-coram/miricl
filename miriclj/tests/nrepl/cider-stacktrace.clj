(ns cider.diagnostic)
(defn problem [x]
  (throw (java.lang.RuntimeException. "outer failure" (Exception. "inner failure"))))
(defn caller [x]
  (inc (problem x)))
(caller 42)
