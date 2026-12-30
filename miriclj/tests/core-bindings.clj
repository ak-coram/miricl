(ns core-bindings-check)

(def ^:dynamic *color* :blue)
(def fixed 1)
(assert (try (pop-thread-bindings) false (catch Exception _ true)))
(assert (try (push-thread-bindings {#'*color* :red #'fixed 2}) false (catch Exception _ true)))
(assert (try (push-thread-bindings {#'*ns* :invalid}) false (catch Exception _ true)))
(assert (= :blue *color*))
(assert (not (thread-bound? #'*color*)))

(let [start *ns*
      alternate (create-ns 'bindings.alternate)]
  (assert (nil? (push-thread-bindings {#'*color* :red #'*ns* alternate})))
  (try
    (assert (= alternate *ns*))
    (assert (= :red (get (get-thread-bindings) #'*color*)))
    (assert (= :red (deref (future *color*))))
    (assert (deref (future (try (pop-thread-bindings) false (catch Exception _ true)))))
    (push-thread-bindings {})
    (try (set! *color* :pink) (finally (pop-thread-bindings)))
    (assert (= :pink *color*))
    (binding [*color* :yellow]
      (assert (try (pop-thread-bindings) false (catch Exception _ true)))
      (assert (= :yellow *color*)))
    (assert (try
              (binding [*color* :black]
                (push-thread-bindings {#'*color* :white #'*ns* start})
                (throw (ex-info "unwind" {})))
              false (catch Exception _ true)))
    (assert (= alternate *ns*))
    (assert (= :pink *color*))
    (finally (pop-thread-bindings)))
  (assert (= start *ns*)))
(assert (= :blue *color*))
(assert (not (thread-bound? #'*color*)))

(let [counter 3
      escaped (with-local-vars [counter 1 other nil]
                (assert (and (var? counter) (thread-bound? counter other)))
                (assert (not (identical? counter other)))
                (assert (nil? (var-get other)))
                (assert (= 2 (var-set counter (inc (var-get counter))) @counter))
                (assert (= 2 (deref (future @counter))))
                (assert (nil? (resolve 'counter)))
                counter)]
  (assert (= 3 counter))
  (assert (and (var? escaped) (not (bound? escaped))))
  (assert (try (var-set escaped 4) false (catch Exception _ true))))
(assert (= 3 (with-local-vars [] 3)))
(assert (try (macroexpand '(with-local-vars [a] a)) false (catch Exception _ true)))

(let [a (atom [])]
  (assert (= [:ok] (io! "Cannot send" (swap! a conj :ok))))
  (assert (try (dosync (io! "Cannot send" (swap! a conj :bad))) false
               (catch Exception e (= "Cannot send" (ex-message e)))))
  (assert (try (dosync (io! (swap! a conj :bad))) false (catch Exception _ true)))
  (assert (= [:ok] @a)))

(let [a (agent 1)]
  (assert (nil? (agent-errors a)))
  (assert (identical? a (await1 (send a inc))))
  (assert (= 2 @a))
  (send a (fn [_] (throw (ex-info "failed action" {}))))
  (let [tick (promise)]
    (while (not (agent-error a)) (deref tick 1 nil)))
  (assert (= (list (agent-error a)) (agent-errors a)))
  (assert (= 2 (clear-agent-errors a)))
  (assert (nil? (agent-error a)))
  (assert (= 3 (deref (await1 (send a inc))))))
(assert (try (await1 :bad) false (catch Exception _ true)))

(let [ns (create-ns 'detach.sample)
      v (intern ns 'answer 42)]
  (alias 'detached ns)
  (refer 'detach.sample :only '[answer])
  (assert (= v (resolve 'answer) (resolve 'detached/answer)))
  (assert (identical? ns (remove-ns 'detach.sample)))
  (assert (nil? (find-ns 'detach.sample)))
  (assert (nil? (remove-ns 'detach.sample)))
  (assert (= 42 @v))
  (assert (identical? ns (:ns (meta v))))
  (assert (nil? (find-ns 'detach.sample)))
  (assert (nil? (get (ns-aliases *ns*) 'detached)))
  (let [other (create-ns 'detach.sample) replacement (intern other 'answer 7)]
    (assert (not (identical? ns other)))
    (assert (not (identical? v replacement)))
    (assert (nil? (resolve 'answer)))
    (assert (try (ns-unmap ns 'answer) false (catch Exception _ true)))
    (assert (= 7 (var-get (find-var 'detach.sample/answer)))))
  (remove-ns 'detach.sample))
(assert (try (remove-ns 'clojure.core) false (catch Exception _ true)))
(assert (find-ns 'clojure.core))
:bindings-passed
