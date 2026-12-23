(ns clojure.core.async
  (:require [clojure.core :as core]
            [clojure.core.async.impl.protocols :as impl]
            [clojure.core.async.impl.channels :as channels]
            [clojure.core.async.impl.buffers :as buffers]
            [clojure.core.async.impl.timers :as timers]
            [clojure.core.async.impl.dispatch :as dispatch]
            [clojure.core.async.impl.mutex :as mutex]
            [miriclj.threads :as threads]))

(defonce ^:private id-gen (atom 0))

(defn- random-array [n]
  (int-array (shuffle (range n))))

(def ^:dynamic *go-thread* nil)

(defn- check-go [op]
  (assert (identical? *go-thread* (threads/current-thread))
          (str op " used not in (go ...) block")))

(defmacro defblockingop [op doc args & body]
  `(defn ~op ~doc ~args
     (when-not (miriclj.internal/can-park?)
       (throw (ex-info "Channel waits require a suspendable thread. Use go, put! or take! in a synchronous callback."
                       {:op '~op})))
     ~@body))
