(ns lib-one.best-name
  (:refer-clojure :exclude (replace))
  (:require [lib-one.fallback-name :as fallback]))
(def choice [fallback/value :exact])
(defn- hidden [] :secret)
(defn replace [x] (inc x))
(def file *file*)
