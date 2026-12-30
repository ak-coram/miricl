(ns core-zip-check
  (:require [clojure.zip :as z]))

;; The location is a metadata-bearing vector, as used by clojure.data.zip.
(let [tree [[1 2] false nil [] [3 [4]]]
      top (vary-meta (z/vector-zip tree) assoc :tag :marked)
      first-child (z/down top)
      last-child (z/rightmost first-child)
      middle (-> first-child z/right z/right)
      nested (-> last-child z/down z/right z/down)]
  (assert (vector? top))
  (assert (z/branch? top))
  (assert (= tree (z/children top)))
  (assert (nil? (z/up top)))
  (assert (nil? (z/prev top)))
  (assert (nil? (z/left first-child)))
  (assert (nil? (z/right last-child)))
  (assert (= last-child (z/rightmost last-child)))
  (assert (= first-child (z/leftmost last-child)))
  (assert (= [[1 2] false] (z/lefts middle)))
  (assert (= [[] [3 [4]]] (z/rights middle)))
  (assert (nil? (z/node middle)))
  (assert (false? (z/node (z/left middle))))
  (assert (nil? (z/down (z/right middle))))
  (assert (= [tree [3 [4]] [4]] (z/path nested)))
  (assert (= [4] (z/node (z/up nested))))
  (assert (= :marked (:tag (meta (z/up (z/edit nested inc))))))
  (assert (= [[1 2] false nil [] [3 [5]]] (z/root (z/edit nested + 2 -1))))
  (assert (= tree (z/root nested)))
  (assert (= [tree [1 2] 1 2 false nil [] [3 [4]] 3 [4] 4]
             (map z/node (take-while (complement z/end?) (iterate z/next top)))))
  (assert (= [4 [4] 3 [3 [4]] [] nil false 2 1 [1 2] tree]
             (map z/node (take-while identity (iterate z/prev nested)))))
  (let [end (z/next (z/replace nested 5))]
    (assert (z/end? end))
    (assert (= end (z/next end)))
    (assert (= [[1 2] false nil [] [3 [5]]] (z/root end)))))

(let [top (z/vector-zip [[1 [2]] 3 4])
      middle (-> top z/down z/right)
      edited (-> middle (z/insert-left :a) (z/insert-right :b))]
  (assert (= 3 (z/node edited)))
  (assert (= [[1 [2]] :a 3 :b 4] (z/root edited)))
  (assert (= [1 [2] 7] (z/node (z/append-child (z/down top) 7))))
  (assert (= [:a [1 [2]] 3 4 :b] (z/root (-> top (z/insert-child :a) (z/append-child :b)))))
  (assert (= [3 4] (z/root (z/remove (z/down top)))))
  (assert (= 2 (z/node (z/remove middle))))
  (assert (= [[1 [2]] 4] (z/root (z/remove middle))))
  (assert (= [[1 []] 3 4] (z/root (-> middle z/prev z/remove))))
  (doseq [op [#(z/insert-left top 0) #(z/insert-right top 0) #(z/remove top)
              #(z/children middle) #(z/insert-child middle 0)]]
    (assert (try (op) false (catch Exception _ true))))
  (assert (= [[1 [2]] 3 4] (z/root middle))))

(let [tree (with-meta '(1 (2 3)) {:type :list})
      edited (-> tree z/seq-zip z/down z/right z/down (z/replace 5) z/root)]
  (assert (seq? edited))
  (assert (= '(1 (5 3)) edited))
  (assert (= {:type :list} (meta edited))))

(let [doc {:tag :root :attrs {:id "a"} :content [{:tag :item :content ["text"]} "end"]}
      loc (z/xml-zip doc)
      text (-> loc z/down z/down)]
  (assert (not (z/branch? text)))
  (assert (= "end" (z/node (z/next text))))
  (assert (= (assoc-in doc [:content 0 :content] ["new"]) (z/root (z/replace text "new"))))
  (assert (= (assoc-in doc [:content 0 :content] nil) (z/root (z/remove text)))))

;; A custom constructor runs only when climbing through an edited branch.
(let [built (atom [])
      root {:id 1 :kids [{:id 2 :kids [:x]} {:id 3 :kids []}]}
      loc (z/zipper map? (comp seq :kids)
                    (fn [n kids]
                      (swap! built conj (:id n))
                      (assoc n :kids (vec kids)))
                    root)
      x (-> loc z/down z/down)]
  (assert (= root (z/root x)))
  (assert (= [] @built))
  (assert (= (assoc-in root [:kids 0 :kids] [:y]) (z/root (z/replace x :y))))
  (assert (= [2 1] @built))
  (assert (= {:id 7 :kids [:z]} (z/make-node loc {:id 7} [:z]))))
:zip-passed
