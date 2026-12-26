(ns probe
  (:refer-clojure :exclude [ns-name])
  (:require [clojure.string :as s]
            [sample.first :as conflict]
            [sample.first :as alternate]
            [sample.second :as conflict]
            [clojure.set :refer [union union intersection]])
  (:import [java.util UUID Date]))
(import '[java.sql Timestamp])
(defn- uncalled [v] v)
(defn join [used {:keys [lost] :as opts} _skip]
  (let [seen (union used opts)
        unused 3
        f (fn [x & ys] [x ys])]
    [(f) (if-let [x (first seen)] x) (and seen) (UUID/randomUUID)]))
(defn dispatch
  ([x] x)
  ([x y & more] [x y more]))
(dispatch)
(letfn [(pick [x] x)] (pick 1 2))
(let [a 1 dangling] a)
(defn bad ([a] a) ([b] b))
(defn wrong [m] (select-keys m))
(= :x)
(def also (fn [x] x))
(probe/also)
(let (x 1) x)
(:lookup)
([:value] 1 2)
(#{42})
({:a 1})
(true 1)
(map (fn [x y] [x y]) [:one])
(map #(vector %2) [:one])
(let [combine (fn [a] a)] (reduce combine 0 [1]))
(update {} :k (fn [] 0))
((fn [z] z))
(defn repeats [p p] p)
(case k (:a :b) 1 :b 2 'quoted 3 0)
(if :test)
(when :condition)
(try :missing)
(let [] 42)
(do 42)
(defn statements [a] [:unused] a)
(defn recur-size [a] (recur a a))
(loop [a 0] (recur (inc a)) a)
(recur)
