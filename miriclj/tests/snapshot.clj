(ns snapshot-check)
(def basket {[:pear] ^{:source "market"} #{:ripe}})
(def held-var #'basket)
(def held-key :pear)
(def held-instant (js/Temporal.Instant.fromEpochNanoseconds 1700000000123456789N))
(def held-error (ex-info "market" {:fruit :pear}))
(def ticket-matcher (re-matcher #"([A-Z]+)-([0-9]+)" "AX-1 BZ-22"))
(defn saved-lookup [key] (get basket key))

;; Save a shared tail just before crossing into the next vector block.
(def held-cursors
  (mapv (fn [xs]
          (let [alias (with-meta xs {:saved true})]
            [xs alias (next alias)]))
        [(range 30 35) (nthnext (vec (range 35)) 30)]))
(def cursor-offset (atom 0))

(defprotocol Stored (stored [this]))
(deftype Saved [v] Stored (stored [_] v) clojure.lang.IFn (invoke [_] v))
(def saved-object (->Saved 13))

(definterface Detail (owner []) (detail []))
(defn failure [n]
  (proxy [RuntimeException Detail] [(str n)]
    (owner [] this)
    (detail [] n)))
(def saved-error (failure 7))
(def saved-grid (make-array Long/TYPE 2 3))
(aset saved-grid 0 (long-array [42]))

;; Only the guest function survives in a Var. Each invocation constructs fresh
;; host objects, including after the image is restored in a fresh JS realm.
(defn saved-callback [x & args] (+ x 2))
(def saved-add +)
(def saved-inc-prime inc')
(defn saved-inline-increment [x] (inc' x))
(defn saved-live-increment [x] (#'inc' x))
(def saved-linked-increment
  (binding [*compiler-options* {:direct-linking true}]
    (eval '(fn [x] (inc' x)))))
;; Keep the replacement installed when the runner saves the image.
(alter-var-root #'clojure.core/inc' (constantly vector))
(defn user-result [] :before)
(def linked-user-result
  (binding [*compiler-options* {:direct-linking true}]
    (eval '(fn [] (user-result)))))
(defn user-result [] :after)
(defn callback-check []
  (let [callbacks (js/Set. #js [saved-callback saved-callback])]
    (and (== 1 (.-size callbacks))
         (== 42 (aget (.map #js [40] saved-callback) 0)))))
