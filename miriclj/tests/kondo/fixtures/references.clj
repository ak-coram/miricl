(ns navigation.caller
  (:require [navigation.provider :as p :refer [transform]]))  ; global
"😀" (p/transform) (navigation.provider/transform 1) (transform 2)  ; global global global
(let [{:keys [transform]} {}]  ; local-definition
  [transform (transform 3) (p/transform 4) #'transform])  ; local local global global
#?(:clj (transform :jvm) :miriclj (p/transform :wasm))  ; skip global
#_:clj-kondo/ignore (p/transform :suppressed)  ; global
#_ (transform :discarded)  ; skip
'(transform :data)  ; skip
(comment (transform :commented))  ; skip
(p/opaque transform)  ; skip
(-> :input transform (p/transform))  ; global global
(p/hidden)
(let [transform transform]  ; outer-definition global
  (let [transform transform] [transform]))  ; inner-definition outer inner
(defn earlier [] (late))
(defn late [] (late))
(defn arities ([value] value) ([value y] [value y]))
(letfn [(a [x] (b x)) (b [x] (a x))] (a 1))
(declare promised)
(promised)
(defn promised [] :ready)
(def ^:dynamic flag :off)
(binding [flag :on] (set! flag :visible) flag)
