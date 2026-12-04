;; A rain gauge sometimes reports a reading before it has been checked.
(def rainfall
  [{:mm 4 :checked? true}
   {:mm 90 :checked? false}
   {:mm 7 :checked? true}])

(def checked-mm
  (comp (filter :checked?) (map :mm)))

;; Apply the same transducer twice: collect the readings, then sum them.
[(into [] checked-mm rainfall)
 (transduce checked-mm + 0 rainfall)]
