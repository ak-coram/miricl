[(identical? held-var #'basket)
 (identical? held-key :pear)
 (= (:source (meta (saved-lookup '(:pear)))) "market")
 (= (saved-lookup '(:pear)) #{:ripe})
 (= (:fruit (ex-data held-error)) :pear)
 (when true :ok) (stored saved-object) (saved-object) (callback-check)
 (parse-long (nth (re-find ticket-matcher) 2))]
