(ns launcher.ports
  (:require (miriclj/target-case
              :browser ["./browser module.mjs" :as web]
              :node ["./node module.mjs" :as node]
              :default nil)))

(defn values-now []
  (miriclj/target-case :browser (web/compute 2) :node (node/compute 3) :default nil))
