(ns navigation.provider)
(defn transform [x] (if x (transform nil) x))  ; definition global
(defn- hidden [] :secret)
(defmacro opaque [_] nil)
