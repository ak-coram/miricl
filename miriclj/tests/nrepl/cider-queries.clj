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
