(assert (= 42 (saved-linked-increment 41)))
(assert (= held-instant #inst "2023-11-14T22:13:20.123456789Z"))
(assert (= 1700000000123456789N (.-epochNanoseconds held-instant)))
(assert (= [:before :after] [(linked-user-result) (user-result)]))
(assert (= 9 (.detail (failure 9))))
(assert (try (throw saved-error)
             (catch RuntimeException e
               (and (instance? Detail e) (identical? saved-error (.owner e))
                    (= 7 (.detail e)) (= "7" (ex-message e))))))
(assert (try (aset saved-grid 0 (int-array 1)) false (catch Exception _ true)))
(assert (= [42 0] [(aget saved-grid 0 0) (aget saved-grid 1 0)]))
(let [offset (swap! cursor-offset inc)]
  (doseq [[xs alias tail] held-cursors]
    (assert (identical? tail (rest xs)))
    (assert (identical? tail (next alias)))
    (assert (= (+ 30 offset) (first (nthnext alias offset))))))
(assert (= 42 (saved-inline-increment 41)))
(assert (= [41] (saved-live-increment 41) (#'clojure.core/inc' 41)))
(with-redefs [clojure.core/inc' saved-inc-prime]
  (assert (= "9223372036854775808N" (pr-str (saved-inline-increment 9223372036854775807)))))
[(identical? held-var #'basket)
 (identical? held-key :pear)
 (= (:source (meta (saved-lookup '(:pear)))) "market")
 (= (saved-lookup '(:pear)) #{:ripe})
 (= (:fruit (ex-data held-error)) :pear)
 (when true :ok) (stored saved-object) (saved-object) (callback-check)
 (with-redefs [clojure.core/+ vector]
   (and (= 42 (saved-callback 40))
        (= 6 (reduce saved-add 0 [1 2 3]))
        (= [[0 1] 2] (reduce + 0 [1 2]))
        (= "9223372036854775808N" (pr-str (saved-add 9223372036854775807 1)))))
 (parse-long (nth (re-find ticket-matcher) 2))]
