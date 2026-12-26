(ns probe
  (:refer-clojure :exclude [select-keys])
  (:require [clojure.string :as s]
            [clojure.set :refer [union]]
            [custom.library :as custom]
            [other :as-alias o]
            [side.effects])
  (:import [java.util UUID Date]))
(import '[java.sql Timestamp])
(defn timestamp [^Timestamp t] t)
(defn- helper [m] (clojure.core/select-keys m [:x]))
(defn join [a b {:keys [n] :or {n a}} _skip]
  (let [seen (union a b)
        sfx (fn [x & ys] (s/join x ys))
        pick (fn [v] v)]
    [(sfx "-" n) (pick seen) (probe/helper {}) (UUID/randomUUID) (Date.)]))
(defn dispatch
  ([x] x)
  ([x y & more] [x y more]))
(dispatch 1)
(dispatch 1 2 3)
(let [dispatch identity] (dispatch 1))
(let [x 1 x (inc x)] (fn [] x))
(let [x 1] (if-let [x (find {:k "k"} :k)] x x))
(letfn [(right [v] (left v)) (left [w] w)] (right 1))
(for [x [1 2] :let [y (inc x)] :when (odd? y)] y)
(-> 1 (dispatch))
;; This excluded core name must not receive the core arity check.
#_{:clj-kondo/ignore [:unresolved-symbol]} (select-keys {})
(custom/if a :yes)
(custom/let [ignored 1] a)
(custom/= a)
(let [= identity] (= 1))
[(#{1} 1) ({:a 2} :a :unknown) ([1 2] 0) (:a {})]
(map (fn [x y] [x y]) [:one] [:two])
(map (fn [x y] [x y]))
(map #(vector % %&) [:one] [:two])
(let [map identity] (map (fn [] 1)))
(update {} :k (fn [v delta] [v delta]) 2)
(defn positional [x _ _] (case x (:a :b) 1 :c 2 0))
(defn forward [x & args] (if x (recur nil args) args))
(loop [a 0 b 1] (if (pos? a) b (recur (inc a) b)))
(try (when :condition (println :yes)) (catch Exception _e nil))
(if :condition (do (println :before) :result) 0)
(let [a 1] (let [b a] b) a)
'(let [unused 1] (dispatch))
#_ (let [unused 1] (dispatch))
#_:clj-kondo/ignore (let [unused 1] (dispatch))
(import '[java.util Calendar])
(let [cal ^Calendar (factory/make)] cal)
