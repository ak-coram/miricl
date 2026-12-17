;; definitions
(ns cider.invoice)
(defn charge "Return the total." ([amount] amount) ([amount fee] (+ amount fee)))
(def ^:private secret 7)
(defn unpack [[x y] & more] x)
(defmacro twice [n] (list 'clojure.core/+ n n))

;; aliases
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
