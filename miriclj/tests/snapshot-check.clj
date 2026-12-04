[(identical? held-var #'basket)
 (identical? held-key :pear)
 (= (:source (meta (saved-lookup '(:pear)))) "market")
 (= (saved-lookup '(:pear)) #{:ripe})
 (= (:fruit (ex-data held-error)) :pear)
 (when true :ok) (stored saved-object) (saved-object) (callback-check)
 (with-redefs [clojure.core/+ vector]
   (and (= [40 2] (saved-callback 40))
        (= "9223372036854775808N" (pr-str (saved-add 9223372036854775807 1)))))
 (parse-long (nth (re-find ticket-matcher) 2))]
