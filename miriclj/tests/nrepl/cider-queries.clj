;; definitions
(ns cider.invoice)
(defn charge "Return the total." ([amount] amount) ([amount fee] (+ amount fee)))
(def ^:private secret 7)
(defn unpack [[x y] & more] x)
(defmacro twice [n] (list 'clojure.core/+ n n))

;; missing-referral
(require '[cider.invoice :as stale :refer [not-defined]])

;; aliases
(ns ledger.pending)
(def later :pending)
(ns cider.checkout (:require [cider.invoice :as inv]
                             [ledger.pending :refer [later]]))

;; expansion
(inv/twice (inv/twice 1))

;; malformed
(inv/twice 1) (def bad 2)

;; method
(__prefix__ js/Math 1 2)

;; property
(let [u (js/URL. "ignored")] (__prefix__ u))

;; constructor
(__prefix__ (new js/Map))

;; long
(. js/Math __prefix__ 1 2)

;; nested
(. js/Math (__prefix__ 1 2))

;; literal
(__prefix__ #js {:camelCase 1})

;; array
(__prefix__ #js [])

;; text
(__prefix__ "example")

;; unknown
(__prefix__ (make-unknown))

;; sequential
(let [older 1 selected (__prefix__ older) later 2] selected)

;; patterns
(fn named [[hd & more :as all] {:keys [user/id] v :value :as object :or {v 0}}]
  [__prefix__])

;; alternative
(let [outer-scope 1]
  (if-let [inner-scope outer-scope] inner-scope __prefix__))

;; arities
(defn multiple ([left] left) ([right & rs] __prefix__))

;; mutually-recursive
(letfn [(left [x] (right x)) (right [y] (__prefix__ y))]
  (left 1))

;; support
(let [out 0]
  (try (inc out) (catch :default problem __prefix__)))

;; dynamic
(binding [*out* nil]
  (with-redefs [map inc]
    (let [map 2 map 3] __prefix__)))

;; var-only
(with-redefs [map inc] __prefix__)

;; anonymous
(let [outer 1] #(+ __prefix__ %))

;; shadowed-macro
(let [let f] (let [unbound 1] __prefix__))

;; shadowed-receiver
(let [obj js/Math] (fn [obj] (__prefix__ obj)))

;; alternative-receiver
(let [obj js/Math] (if-let [obj false] obj (__prefix__ obj)))

;; restart
(let [amount 1]
  (restart-case (charge amount) (:retry [price] __prefix__) (:skip [other] other)))

;; incomplete
(let [x 1] (__prefix__ x)

;; comprehension
(for [row rows :let [total (sum row)] :when (pos? total) col row] __prefix__)

;; effects
(let [local (def completion-side-effect true)
      extra #unrecognized (throw (ex-info "no" {}))]
  __prefix__)

;; absent
(resolve 'completion-side-effect)

;; quoted
(let [hidden 1] '(__prefix__))

;; version
(clojure-version)

;; providers
(ns cider.payment)
(defn charge [amount] amount)
(def later 9)
(def ^:completion/hidden internal-price 1)
(def unpaid)
(defrecord Receipt [total])
(ns cider.register (:require [cider.invoice :as inv :refer [unpack]]
                             [ledger.pending :refer [later]]))
(def local-price 1)

;; receipt
(ns cider.customer (:require [cider.payment :refer [Receipt ->Receipt]]))
(instance? Receipt (->Receipt 12))

;; missing-buffer
(ns acme.order-item)
(bill/unpack [(twice 21) 0])
