;; definitions
(ns cider.origin)
(defn child [x] (inc x))
(defn parent [x] (child x))
(def answer 42)
(ns cider.consumer (:require [cider.origin :as origin :refer [child]]))
(defn caller [x] (origin/parent x))

;; call
(cider.consumer/caller 4)

;; replace
(ns cider.origin)
(defn child [x] (+ x 10))

;; restored
(cider.origin/child 4)

;; missing
(resolve 'cider.origin/child)

;; fresh
(ns cider.origin)
(defn child [x] (+ x 20))
(child 4)

;; referrals
(ns cider.consumer)
[(origin/child 4) (child 4) (caller 4)]

;; refer
(require '[cider.origin :refer [parent]])

;; unmap
(ns-unmap 'cider.consumer 'parent)
(ns-unmap 'cider.consumer 'inc)
[(resolve 'parent) (resolve 'inc)]

;; validator
(ns cider.origin)
(def armed (atom false))
(defn guarded [] 10)
(set-validator! #'guarded
  (fn [candidate]
    (when @armed
      (reset! armed false)
      (alter-var-root #'guarded (fn [old] (fn [] 88))))
    true))
(reset! armed true)

;; validate
[(guarded) @armed]

;; watcher
(defn watched [] 1)
(add-watch #'watched :swap
  (fn [k v old current]
    (remove-watch v k)
    (alter-var-root v (fn [previous] (fn [] 99)))))

;; observe
(watched)

;; temporary
(ns cider.retired)
(defn gone [] 1)
(ns cider.consumer (:require [cider.retired :as retired :refer [gone]]))

;; remove
(remove-ns 'cider.retired)

;; absent
(find-ns 'cider.retired)

;; recreate
(create-ns 'cider.retired)

;; print-settings
(set! *print-length* 1)
(set! *print-level* 1)
(set! *print-meta* true)
(set! *print-namespace-maps* true)

;; print-value
(with-meta [{:item/key 1} 2] {:flag true})

;; print-duplicate
(set! *print-dup* true)
