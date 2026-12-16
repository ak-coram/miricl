(def observations (atom []))
(def original (ex-info "Original problem" {:sku :cable}))
(defmacro failing-inner [x]
  (swap! observations conj [:inner x])
  (throw (ex-info "Expected a local" {:input x} original)))
(defmacro failing-outer [x]
  (swap! observations conj [:outer (first &form) (contains? &env x)])
  (list 'failing-inner x))
(defmacro missing-branch [x] (list 'if x))
(defmacro forward [expr] (list 'do expr))
(defmacro recursive-expansion [] (list 'recursive-expansion))
(defmacro deferred-problem [] (list 'throw 'original))
(defn faulty-worker
  ([x] (throw (ex-info "Single" {:x x})))
  ([x y] (throw (ex-info "Double" {:x x :y y})))
  ([x y z & remaining] (throw (ex-info "Many" {:remaining remaining}))))
(def old-worker faulty-worker)
(defn nested [arg]
  (fn [] [(faulty-worker arg)]))
(def old-callback (nested :callback))
(defn descend [n]
  (if (zero? n)
    (throw original)
    [(descend (dec n))]))
(def pending (lazy-seq (throw original)))
(defprotocol Diagnose (diagnose [this]))
(deftype Broken [] Diagnose
  (diagnose [_] (throw original)))
(def missing-var)
