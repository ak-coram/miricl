(ns replay.app)

(def compiling? *compile-files*)

(def events (atom []))
(defn record! [step]
  (swap! events conj [step (ns-name *ns*) *file*]))

(record! :before)
(require '[replay.outer :as outer :refer [answer]])
(record! :after)
;; The transitive dependency must already be loaded.
(require '[replay.leaf :as direct])
(def result [outer/answer answer (direct/add-to 0)])

;; The initializer must run inside these bindings and after this effect.
(def ^:dynamic *phase* :wrong)
(binding [*phase* :bound]
  (record! :before-binding)
  (when-not (find-ns 'replay.bound)
    (require 'replay.bound)))
(def first-failed? (try (requiring-resolve 'other.retry/answer)
                        false (catch Exception _ true)))
(def retry-result (deref (requiring-resolve 'other.retry/answer)))
