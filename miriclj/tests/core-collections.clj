(ns core-collections-check)

(let [m (with-meta (sorted-map :one nil :two false) {:source :table})
      updated (update-keys m name)]
  (assert (= {"one" nil "two" false} updated))
  (assert (= (meta updated) (meta m)))
  (assert (= {} (update-keys nil inc))))

(assert (distinct? nil))
(assert (distinct? nil false 0 0.0 [] {}))
(assert (not (distinct? :head nil false nil)))
(assert (not (distinct? [1] 2 '(1))))
(assert (= 8 (bounded-count 2 (range 8))))
(assert (= 2 (bounded-count 5 (map inc '(1 2)))))
(assert (= 3 (bounded-count 3 (repeat :item))))
(assert (zero? (bounded-count -1 (repeat nil))))

(let [v [1 2 3]]
  (assert (every? indexed? [v (subvec v 1) (transient v) (find {:k 1} :k)]))
  (assert (not-any? indexed? [nil (seq v) (list 1) "abc" (int-array v) (range 8)])))

(let [xs (reify clojure.lang.Indexed
           (count [_] 3)
           (nth [_ i] (* i i))
           (nth [_ i fallback] (if (< -1 i 3) (* i i) fallback)))]
  (assert (and (indexed? xs) (counted? xs)))
  (assert (= 3 (bounded-count 1 xs)))
  (assert (= 4 (nth xs 2) (nth xs 2 :miss)))
  (assert (= :miss (nth xs 3 :miss))))

(let [smap {false nil nil :missing :x false :y :x}
      v (with-meta [false nil :x :y :z] {:source :items})
      want [nil :missing false :x :z]
      out (replace smap v)]
  (assert (and (vector? out) (= (meta v) (meta out))))
  (assert (= want out (replace smap (seq v)) (into [] (replace smap) v)))
  (assert (= [false nil :x :y :z] v))
  (assert (= [:missing :missing] (take 2 (replace smap (repeat nil))))))

(assert (= [nil nil] (replicate 2 nil)))
(let [[left right] (splitv-at 3 (range))]
  (assert (and (vector? left) (= [0 1 2] left)))
  (assert (= [3 4] (take 2 right))))
(assert (= [[] [1 2]] (splitv-at -1 [1 2])))
(assert (= [[1 2] []] (splitv-at 3 '(1 2))))
(assert (= [[0 1] [2 3]] (partitionv 2 (range 5))))
(assert (= [[0 1] [3 4]] (partitionv 2 3 (range 5))))
(assert (= [[0 1 2] [2 3 :pad]] (partitionv 3 2 [:pad] (range 4))))
(assert (= [[0 1 2] [3 :pad]] (partitionv 3 3 [:pad] (range 4))))
(let [parts (partitionv-all 2 (range 5))]
  (assert (every? vector? parts))
  (assert (= [[0 1] [2 3] [4]] parts (into [] (partitionv-all 2) (range 5)))))
(assert (= [[0 1] [1 2] [2]] (partitionv-all 2 1 (range 3))))
(assert (= [[0 1] [2 3]] (take 2 (partitionv 2 (range)))))
(doseq [xf [partition-all partitionv-all] n [0 -1 1.5 nil]]
  (assert (try (into [] (xf n) [1 2]) false (catch Exception _ true))))
(assert (= [[1 2] [3]] (into [] (partition-all 2) [1 2 3])))

(let [sc (sorted-set 1 3 5 7)
      sm (sorted-map-by > 1 :a 3 :b 5 :c 7 :d)]
  (assert (= [3 5 7] (subseq sc > 1)))
  (assert (= [7 5] (rsubseq sc >= 5)))
  (assert (= [1 3] (subseq sc <= 3)))
  (assert (= [5 3 1] (rsubseq sc < 7)))
  (assert (= [3 5] (subseq sc >= 2 < 7) (reverse (rsubseq sc >= 2 < 7))))
  (assert (nil? (subseq sc > 7)))
  (assert (nil? (rsubseq sc < 1)))
  (assert (empty? (subseq sc >= 5 < 3)))
  (assert (= [[5 :c] [3 :b]] (subseq sm > 7 <= 3)))
  (assert (= [[3 :b] [5 :c]] (rsubseq sm > 7 <= 3)))
  (assert (= [7 5 3 1] (keys sm)))
  (assert (try (doall (subseq {} > 1)) false (catch Exception _ true))))

;; The key returned at an inclusive boundary is the one stored in the tree.
(let [m (sorted-map-by #(compare (first %1) (first %2)) [0] 0 [1 :original] 1)]
  (assert (= [[[1 :original] 1]] (subseq m >= [1 :other]))))

(let [events (atom [])
      xs (lazy-cat (do (swap! events conj :first) [1])
                   (do (swap! events conj :second) [2]))]
  (assert (empty? @events))
  (assert (= 1 (first xs)))
  (assert (= [:first] @events))
  (assert (= [1 2] xs))
  (assert (= [:first :second] @events)))

(let [calls (atom [])
      cached (memoize (fn [& args] (swap! calls conj args) (last args)))]
  (dotimes [_ 2]
    (assert (nil? (cached)))
    (assert (false? (cached :x false)))
    (assert (= 2 (cached :x 2))))
  (assert (= [nil [:x false] [:x 2]] @calls)))

(assert (= :done (trampoline (fn [] :done))))
(assert (= [:done] (trampoline (fn bounce [n] (if (zero? n) [:done] #(bounce (dec n)))) 500)))

(let [items [nil nil false false nil 1 2 2]
      distinct-runs [nil false nil 1 2]
      runs [[nil nil] [false false] [nil] [1] [2 2]]
      groups (partition-by identity)
      deduped (dedupe)]
  (dotimes [_ 2]
    (assert (= distinct-runs (dedupe items) (into [] deduped items)))
    (assert (= runs (partition-by identity items) (into [] groups items))))
  (assert (= [:a :a] (take 2 (first (partition-by identity (repeat :a))))))
  (assert (= [[nil nil]] (into [] (comp groups (take 1)) items)))
  (assert (= [[2 2]] (into [] (comp groups (take 1)) [2 2])))
  (assert (= [] (into [] groups nil))))

(let [calls (atom []) complete (fn [xs] (swap! calls conj xs) (count xs))
      rf (completing conj complete)
      stop (halt-when zero? vector)]
  (assert (= [2 0] (transduce stop rf [] [1 2 0 3])))
  (assert (= [[1 2]] @calls))
  (assert (= 3 (transduce stop rf [] [1 2 3])))
  (assert (= [[1 2] [1 2 3]] @calls))
  (assert (nil? (into [] (halt-when nil?) [:start nil :unreached])))
  (assert (false? (into [] (halt-when false?) [false]))))

;; A fresh traversal gets a new transducer state. A reduction with an
;; explicit initial value must not require the reducer's completion arity.
(let [events (atom [])
      xs (eduction (map (fn [x] (swap! events conj x) (inc x))) (take 2) (range))]
  (assert (empty? @events))
  (assert (= [1 2] (reduce (fn [acc x] (conj acc x)) [] xs)))
  (assert (= [0 1] @events))
  (assert (= [1 2] (seq xs)))
  (assert (= [0 1 0 1] @events))
  (assert (= 3 (reduce + xs))))
(assert (= [1 2] (into [] (eduction [1 2]))))

(let [calls (atom [])
      items (iteration (fn [k] (swap! calls conj k) (cond (nil? k) false (false? k) 1 :else nil)))]
  (assert (empty? @calls))
  (assert (= [false 1] (into [] items)))
  (assert (= [nil false 1] @calls))
  (assert (= [false 1] (seq items))))

(let [ks (atom [])
      xs (iteration identity :initk 4 :somef pos? :vf inc
                    :kf (fn [x] (swap! ks conj x) (when (> x 2) (dec x))))]
  (assert (= 5 (reduce (fn [_ x] (reduced x)) nil xs)))
  (assert (empty? @ks))
  (assert (= [5 4 3] (into [] xs)))
  (assert (= [4 3 2] @ks)))

(let [b (chunk-buffer 4)]
  (chunk-append b nil)
  (chunk-append b false)
  (assert (= 2 (count b)))
  (let [c (chunk b)
        seen (atom false)
        tail (lazy-seq (reset! seen true) [:tail])
        xs (chunk-cons c tail)]
    (assert (and (indexed? c) (counted? c) (chunked-seq? xs)))
    (assert (= 2 (count c)))
    (assert (nil? (nth c 0 :miss)))
    (assert (false? (nth c 1)))
    (assert (= :miss (nth c 2 :miss)))
    (assert (= [nil false] (reduce conj [] c)))
    (assert (identical? tail (chunk-rest xs)))
    (assert (false? @seen))
    (assert (= [:tail] (chunk-next xs)))
    (assert @seen)
    (assert (= [nil false :tail] xs)))
  (assert (try (chunk b) false (catch Exception _ true)))
  (assert (try (chunk-append b :late) false (catch Exception _ true))))

;; Preserve explicit block boundaries, even when larger than a vector node.
(let [b (chunk-buffer 41)]
  (dotimes [i 41] (chunk-append b i))
  (assert (try (chunk-append b :extra) false (catch Exception _ true)))
  (let [xs (chunk-cons (chunk b) nil)]
    (assert (= 41 (count (chunk-first xs))))
    (assert (= 40 (count (chunk-first (next xs)))))
    (assert (= 41 (count (chunk-first (seq (map inc xs))))))
    (assert (= (range 41) (reduce conj [] xs)))
    (assert (= '() (chunk-rest xs)))
    (assert (nil? (chunk-next xs)))
    (assert (identical? xs (chunk-cons (chunk (chunk-buffer 0)) xs)))))

(let [xs (nthnext (vec (range 35)) 31)]
  (assert (= [31] (reduce conj [] (chunk-first xs))))
  (assert (= [32 33 34] (chunk-rest xs))))
(assert (= [5 3 1 -1] (reduce conj [] (chunk-first (range 5 -2 -2)))))
(assert (= [1 3 5] (reduce conj [] (chunk-first (seq (filter odd? (range 6)))))))
(doseq [op [#(chunk-first [1]) #(chunk-next nil) #(chunk-rest '(1))
            #(chunk-buffer -1) #(chunk-buffer 1.5) #(chunk-buffer 4294967296) #(chunk-append [] nil)
            #(chunk 1) #(chunk-cons [] nil)]]
  (assert (try (op) false (catch Exception _ true))))

(assert (empty? (seque nil)))
(assert (= [nil false :x nil] (seque 1 [nil false :x nil])))
(assert (= (range 20) (take 20 (seque 3 (range)))))
(doseq [size [0 -1 nil 1.5]]
  (assert (try (seque size [1]) false (catch Exception _ true))))

;; An unconsumed source fills its buffer without a reader. Reusing the
;; same result must not ask the producer to replenish a slot twice.
(let [seen (atom 0) ready (promise)
      xs (seque 2 (repeatedly (fn []
                                (let [i (swap! seen inc)]
                                  (when (= i 2) (deliver ready true))
                                  i))))]
  (assert (deref ready 5000 false))
  (assert (= 2 @seen))
  (dotimes [_ 2] (assert (= [1 2 3 4] (take 4 xs))))
  (assert (<= @seen 6)))

(let [xs (binding [*print-level* 7] (seque 1 (repeatedly 3 (fn [] *print-level*))))]
  (assert (= [7 7 7] xs)))
(let [xs (seque 3 (lazy-cat [nil false] (throw (ex-info "source" {:at 2}))))]
  (assert (= [nil false] (take 2 xs)))
  (dotimes [_ 2]
    (assert (= {:at 2} (try (nth xs 2) (catch Exception e (ex-data e)))))))

:collections-passed
