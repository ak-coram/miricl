(ns batch.calls (:require [batch.defs :as d]))
(defn earlier [x] (d/call-target x))
(def copied d/target)
(defn call-copy [x] (copied x))
(defn through-var [x] (#'d/target x))
(defn open-call [] (d/open-target))
(defn increment [x] (-> x inc))

(ns clojure.core)
(defn batch-call [x] (batch.defs/call-target x))

(ns batch.defs)
(defn target [x] [:second x])
(defn ^:redef open-target [] :replacement)

(ns batch.calls)
(defn later [x] (d/target x))

(ns ^:miriclj/direct-linking batch.linked)
(defn call-target [x] (batch.defs/target x))

(ns ^{:miriclj/direct-linking false} batch.live)
(defn call-target [x] (batch.defs/target x))
