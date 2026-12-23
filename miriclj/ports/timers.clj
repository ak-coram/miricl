(ns clojure.core.async.impl.timers
  (:require [clojure.core.async.impl.channels :as channels]
            [clojure.core.async.impl.protocols :as impl]))

(defn timeout [msecs]
  (let [ms (long msecs) c (channels/chan nil)]
    (future
      (deref (promise) ms nil)
      (impl/close! c))
    c))
