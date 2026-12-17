(ns batch.module
  (:require #?(:miriclj ["./local module.mjs" :as local :refer [current compute]]
               :default ["ignored"])))

(defn measure [n] (this-as self (local/compute (+ n (.-offset self)))))

(defn values-now []
  [current (compute 2) (local/compute 3)
   (.measure #js {:measure measure :offset 3} 1)])
(defn exercise []
  (let [before (values-now)]
    (local/change 5)
    [before (values-now)]))
