(ns probe.resolved
  (:require [unavailable.lib :as pending :refer [later]]
            ["ui" :as ui :refer [initialize]]))
(declare arrives)
(defn before [] (arrives))
(defn arrives [] (before))
(defn recursive [x] (if x (recursive false) nil))
(defn apply-it [{:keys [callback]}] (callback))
(defmacro ignore-body [_form] nil)
(ignore-body (not-code))
(defprotocol Getter (lookup-value [item]))
(defrecord Item [value])
(lookup-value (->Item 1))
(map->Item {:value 2})
(letfn [(first-fn [] (second-fn)) (second-fn [] nil)] (first-fn))
(let [f identity g (f identity)] (g 2))
((fn again [x] (if x (again nil) x)) 1)
(map #(% 1) [identity])
(map inc [1])
(clojure.core/+ 1 2)
(js/console.log (initialize))
(ui/render)
(pending/unknown)
(later)
(.trim " string ")
(Exception. "message")
'(quoted-call)
(quote (also-quoted))
(comment (not-evaluated))
#_ (discarded)
#_:clj-kondo/ignore (suppressed)
#_{:clj-kondo/ignore [:unresolved-symbol]} (also-suppressed)
[before arrives recursive lookup-value ->Item map->Item Item]
(defn checked [x] {:pre [(number? x)] :post [(= x %)]} x)
(let [x 1 y x] (checked y))
[(ignore-body not-code) (ignore-body (not-code non-argument))]
[pending/unknown later ui js/console.log initialize]
(pending/unknown possibly-data)
(later [possible-binding 1] possible-binding)
#js {:globals [js/window js/document] :module ui}
[nil true false :key ::key -1 +2 2.5 1/2 \space ##NaN ##Inf ##-Inf #"abc" String java.lang.String]
['quoted (quote ignored) (comment not-an-expression) #_ discarded :done]
#reader/data [uninterpreted]
(case :test bare-constant 0 1)
#_{:clj-kondo/ignore [:unresolved-symbol]} suppressed-value
(defmacro macrolet [_bindings & _forms] nil)
(macrolet [(local [name] name)] (local data))
(as-> 1 v (inc v))
(. js/console log :ok)
(. js/console (log :ok))
