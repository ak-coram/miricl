;; Replay transfers against an opening balance. Keep each day's books.
(defn post-transfer [balances [from to amount]]
  (-> balances
      (update from - amount)
      (update to + amount)))

(let [opening {:cash 100 :rail 0 :hotel 0}
      journal [[:cash :rail 28] [:cash :hotel 45] [:hotel :cash 10]]
      days    (reductions post-transfer opening journal)]
  [(mapv :cash days)
   (mapv #(reduce + (vals %)) days)])
