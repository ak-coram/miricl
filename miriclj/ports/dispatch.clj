(ns clojure.core.async.impl.dispatch)

(defn ex-handler [ex]
  (binding [*out* *err*] (println (ex-message ex)))
  nil)

(defn- invoke [f]
  (try (f) (catch Throwable t (ex-handler t))))

(defn exec [f workload]
  ;; All workloads use the green thread scheduler, with conveyed bindings.
  (future (invoke f))
  nil)

(defn run [f]
  (if (:on-caller? (meta f)) (invoke f) (exec f :core-async-dispatch)))
