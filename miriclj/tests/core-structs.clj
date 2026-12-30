(ns core-structs-check)

(defstruct ^:checked point :x :y)
(def point-x (accessor point :x))
(assert (:checked (meta #'point)))
(assert (:macro (meta #'defstruct)))
(doseq [[v signature] [[#'defstruct '([name & keys])] [#'create-struct '([& keys])]
                       [#'struct '([s & vals])] [#'struct-map '([s & inits])]
                       [#'accessor '([s key])]]]
  (assert (= signature (:arglists (meta v))))
  (assert (string? (:doc (meta v)))))

(let [p (struct point false)
      q (with-meta (struct-map point :z 1 :x 7 :x false :z 2) {:source :test})
      m {:x false :y nil :z 2}]
  (assert (and (map? p) (associative? p) (counted? p) (not (record? p))))
  (assert (instance? clojure.lang.IPersistentMap p))
  (assert (not (instance? clojure.lang.IEditableCollection p)))
  (assert (= [[:x false] [:y nil]] (seq p)))
  (assert (= [:x :y :z] (keys q)))
  (assert (= [false nil 2] (vals q)))
  (assert (contains? q :y))
  (assert (nil? (q :y :missing)))
  (assert (= :missing (q :unknown :missing)))
  (assert (= [:z 2] (find q :z)))
  (assert (= q m (into p [[:z 2]]) (conj p [:z 2]) (read-string (pr-str q))))
  (assert (= (hash q) (hash m)))
  (assert (= :hit (get {q :hit} m)))
  (assert (= m (reduce-kv assoc {} q)))
  (assert (and (ifn? point-x) (not (fn? point-x))))
  (assert (= [false 9 false] (mapv point-x [q (assoc q :x 9) (dissoc q :z)])))
  (assert (= 12 (apply point-x [(into q {:x 12})])))
  (assert (= {:source :test} (meta (assoc q :y 4)) (meta (dissoc q :z))))
  (assert (= {:x nil :y nil} (struct point) (struct-map point) (empty q)))
  (assert (nil? (meta (empty q))))
  (assert (nil? (point-x (empty q)))))

;; Declared keys may be any distinct map keys.
(let [s (create-struct nil "k" false [:nested])
      a (struct s 1 2 3 4)
      b (struct-map s [:nested] 4 false 3 nil 1 "k" 2)]
  (assert (= a b))
  (assert (= 1 ((accessor s nil) b)))
  (assert (= 4 ((accessor s [:nested]) a))))

;; Growth beyond a small map must preserve the order and accessor slots.
(let [s (apply create-struct (range 20))
      field (accessor s 19)
      base (apply struct s (range 20))
      more (into base [[:a 1] [:b 2] [:c 3]])
      edited (assoc (dissoc more :b) 19 false)]
  (assert (= (range 20) (take 20 (keys more))))
  (assert (= base (dissoc more :a :b :c)))
  (assert (= 22 (count edited)))
  (assert (= 19 (field base) (field more)))
  (assert (false? (field edited))))

;; Equality with an ordinary map does not give it this definition's slots.
(doseq [bad [#(create-struct) #(create-struct :x :x)
             #(struct nil) #(struct point 1 2 3)
             #(struct-map {} :x 0) #(struct-map point :x 1 :y)
             #(accessor :invalid :x) #(accessor point :extra)
             #(point-x nil) #(point-x {:x 1 :y 2})
             #(point-x (struct (create-struct :x :y) 1 2))
             #(point-x (struct point) :extra)
             #(transient (struct point)) #(dissoc (struct point) :y)]]
  (assert (try (bad) false (catch Exception _ true))))
(assert (= 42 (point-x (struct point 42))))

:structs-passed
