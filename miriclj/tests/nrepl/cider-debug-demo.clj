(ns cider.demo)

(defn plus-fee [amount]
  (+ amount 2))

(defn item [amount]
  (+ #break (inc amount) 1))
