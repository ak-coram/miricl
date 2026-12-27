(ns snapshot-check (:require [clojure.core.async :as a]))
(def saved-queue (into #queue [] (range 70)))
(def held-map (reduce (fn [m k] (assoc m k (- k))) {} (range 545)))
(def held-sibling (assoc (dissoc held-map 15) [1] :one))
(def held-entries (nthnext held-sibling 13))
(def held-next (next held-entries))

(def saved-channel (a/chan 1 (map inc)))
(a/put! saved-channel 41)
(def basket {[:pear] ^{:source "market"} #{:ripe}})
(def held-var #'basket)
(def held-key :pear)
(def held-instant (js/Temporal.Instant.fromEpochNanoseconds 1700000000123456789N))
(def held-error (ex-info "market" {:fruit :pear}))
(def ticket-matcher (re-matcher #"([A-Z]+)-([0-9]+)" "AX-1 BZ-22"))
(defn saved-lookup [key] (get basket key))
(def saved-producer
  (miriclj/prompt-body [p]
    (let [x (miriclj/suspend-to-prompt p 41)] (inc x))))

;; Save a shared tail just before crossing into the next vector block.
(def held-cursors
  (mapv (fn [xs]
          (let [alias (with-meta xs {:saved true})]
            [xs alias (next alias)]))
        [(range 30 35) (nthnext (vec (range 35)) 30)]))
(def cursor-offset (atom 0))
(def saved-pulls (atom []))
(def saved-tail (lazy-seq (swap! saved-pulls conj :tail) (list false nil)))
(def saved-view (with-meta saved-tail {:saved true}))
(def saved-prefix (lazy-seq (swap! saved-pulls conj :head) (cons :now saved-tail)))
(def saved-cursor (seq saved-prefix))
(def steps (atom []))
(def pending-walk (rest (take 4 (iterate (fn [x] (swap! steps conj x) (inc x)) 5))))
(def pending-alias (with-meta pending-walk {:saved true}))

;; Let a private walk force one item. Save before requesting its public cursor.
(def pulled-steps (atom []))
(def pulled-source (iterate (fn [x] (swap! pulled-steps conj x) (inc x)) 10))
(def pulled-part (rest pulled-source))
(def pulled-view (with-meta pulled-part {:saved true}))
(def mapped-view (map inc pulled-view))
(assert (= 12 (first mapped-view)))
;; Capture the pending tail through a recursive call, leaving the
;; first direct request for the source cursor until after restore.
(def pulled-tail
  (let [probe (take 1 pulled-view)]
    (with-redefs [clojure.core/take (fn [n more] (assert (zero? n)) (list more))]
      (second probe))))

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
(def saved-functions
  (let [make (fn [x]
               (fn self ([n & more]
                         (if (zero? n) [self x more] (self (dec n) x)))))
        a (make nil)
        b (make false)]
    [a b (with-meta b {:saved true})]))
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
(defn saved-walk [n] (if (zero? n) :done (saved-walk (dec n))))
(def held-walk saved-walk)
(defn callback-check []
  (let [callbacks (js/Set. #js [saved-callback saved-callback])]
    (and (== 1 (.-size callbacks))
         (== 42 (aget (.map #js [40] saved-callback) 0)))))
