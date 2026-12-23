(ns queue-check
  (:require [clojure.test :refer :all]))

(deftest queue-literals
  (let [log (atom [])
        q #queue [(swap! log conj :a) (swap! log conj :b)]]
    (is (= [[:a] [:a :b]] q))
    (is (= [:a :b] @log)))
  (is (= #queue [1 2] (#(conj #queue [%] 2) 1)))
  (is (= '[x (f)] '#queue [x (f)]))
  (is (= [1 2 3] `#queue [1 ~@[2 3]]))
  (is (thrown? Exception (clojure.edn/read-string "#queue (1 2)")))
  (is (= #queue [1] (clojure.edn/read-string "#queue [1]"))))

(deftest queue-values
  (let [q (conj #queue [nil] false :last)
        tagged (with-meta q {:saved true})]
    (is (and (seq? q) (sequential? q) (counted? q) (coll? q)))
    (is (not (or (list? q) (vector? q) (associative? q))))
    (is (instance? clojure.lang.PersistentQueue q))
    (is (= q [nil false :last] '(nil false :last) tagged))
    (is (= (hash q) (hash [nil false :last])))
    (is (= :hit (get (hash-map q :hit) [nil false :last])))
    (is (= :hit (get (hash-map [nil false :last] :hit) tagged)))
    (is (= {:saved true} (meta (empty (conj (pop tagged) :more)))))
    (is (= "#queue []" (pr-str (empty tagged))))
    (is (nil? (peek q)))
    (is (false? (peek (pop q))))
    (is (= "(false :last)" (pr-str (rest q))))
    (is (= "#queue [nil false :last]" (pr-str q)))
    (let [read-back (clojure.edn/read-string (pr-str q))]
      (is (= q read-back))
      (is (= "#queue [:last]" (pr-str (pop (pop read-back)))))))
  (is (and (empty? #queue []) (nil? (seq #queue [])) (nil? (peek #queue []))))
  (is (= "#queue []" (pr-str (pop #queue [])))))

(defn read-stack [q] [(peek q) (pop q) (conj q :new)])

(deftest stack-dispatch
  (are [q expected] (= expected (read-stack q))
    #queue [:old] [:old [] [:old :new]]
    [1 1]         [1 [1] [1 1 :new]]
    '(1 2)        [1 '(2) '(:new 1 2)])
  (is (= [:peek :pop :new]
         (with-redefs [clojure.core/peek (fn [_] :peek)
                       clojure.core/pop (fn [_] :pop)
                       clojure.core/conj (fn [_ x] x)]
           (read-stack #queue [:old])))))

(deftest persistent-branches
  (let [q (into #queue [] (range 1100))]
    (is (= 1099 (nth q 1099)))
    (is (= :missing (nth q 1100 :missing)))
    (is (= (vec (range 1100)) (vec q)))
    (is (= 6 (reduce (fn [s x] (if (= x 4) (reduced s) (+ s x))) 0 q)))
    ;; Branch before and after rear transfers, retaining the original queue.
    (let [tails (take 1101 (iterate pop q))]
      (is (= (range 1100 -1 -1) (map count tails)))
      (is (= (range 1100) (map peek (take 1100 tails))))
      (doseq [i (range 0 1100 97)]
        (let [xs (nth tails i)
              left (pop (conj xs :left))
              right (conj (pop xs) :right)]
          (is (= (conj (vec (range (inc i) 1100)) :left) left))
          (is (= :right (last right))))))
    (is (= q (range 1100))))
  (let [waiting #queue [[:a true] [:b false] [:c true] [:d false]]
        active (into (empty waiting) (filter second) waiting)]
    (is (= "#queue [[:a true] [:c true]]" (pr-str active)))
    (is (= 4 (count waiting)))))

(successful? (run-tests))
