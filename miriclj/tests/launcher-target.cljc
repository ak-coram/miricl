(ns launcher.target
  (:require (miriclj/target-case
              :browser [launcher.web :as web]
              :node [launcher.node :as node]
              :wasi [launcher.wasi :as wasi]
              :default nil)))

(defn get-url [url]
  ;; An excluded namespace must neither be required nor resolved here.
  (miriclj/target-case
    :browser (web/get-url url)
    :default [:portable url]
    :node (node/get-url url)
    :wasi (wasi/get-url url)))

(defn selected []
  [(get-url :test)
   (miriclj/target-case
     :browser :browser
     :node :node
     :wasi :wasi
     :portable :portable
     :default :other)
   [(boolean (find-ns 'launcher.web))
    (boolean (find-ns 'launcher.node))
    (boolean (find-ns 'launcher.wasi))]
   (miriclj/host-kind)])
