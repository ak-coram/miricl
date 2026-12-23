(ns clojure.core.async.impl.mutex
  (:require [miriclj.threads :as threads]))

;; The upstream handlers expose these two methods for ordered commits.
(definterface Lock (lock []) (unlock []))

(defn mutex []
  (let [m (threads/make-recursive-lock)]
    (reify Lock
      (lock [_] (threads/acquire-recursive-lock m))
      (unlock [_] (threads/release-recursive-lock m)))))
