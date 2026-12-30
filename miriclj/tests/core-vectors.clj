(ns core-vectors-check)

(assert (= '([t] [t & elements]) (:arglists (meta #'vector-of))))
(assert (= '([xform coll]) (:arglists (meta #'->Eduction))))
(doseq [[kind inputs expected]
        [[:boolean [nil false true 0] [false false true true]]
         [:byte [-128 127 2.5] [-128 127 2]]
         [:short [-32768 32767] [-32768 32767]]
         [:int [1 -3.25] [1 -3]]
         [:long [4294967296 0] [4294967296 0]]
         [:char [65 \z] [\A \z]]
         [:float [1 3/2] [(float 1) (float 1.5)]]
         [:double [0 1/8] [0.0 0.125]]]]
  (let [v (apply vector-of kind inputs)
        initial (vector-of kind)]
    (assert (and (vector? v) (indexed? v) (counted? v)))
    (assert (instance? clojure.lang.IPersistentVector v))
    (assert (not (instance? clojure.lang.IEditableCollection v)))
    (assert (= expected v (into initial inputs) (reduce conj initial inputs)))
    (assert (= expected (into [] v)))
    (assert (= (hash v) (hash expected)))
    (assert (= (first expected) (v 0) (get v 0)))
    (assert (= (last expected) (peek v)))
    (assert (= initial (empty v)))
    (assert (= (class v) (class (empty v))))))

;; Views and reductions can start and stop inside different blocks.
(let [v (into (vector-of :int) (range 70))
      view (subvec v 29 37)
      edited (assoc view 3 99.5)
      run (seq (drop 30 v))]
  (assert (= (range 29 37) view))
  (assert (= 32 (nth v 32) (get view 3)))
  (assert (= 99 (nth edited 3)))
  (assert (= 45 (peek (conj edited 45.5))))
  (assert (= (range 36 28 -1) (rseq view)))
  (assert (chunked-seq? (seq v)))
  (assert (= 32 (count (chunk-first (seq v)))))
  (assert (= [30 31] (mapv #(nth (chunk-first run) %) [0 1])))
  (assert (= (range 32 70) (chunk-next run)))
  (assert (= (range 1 71) (map inc v)))
  (assert (= 2415 (reduce + 0 v) (reduce + 0 (rseq v))))
  (assert (= (vec view) (reduce-kv assoc [] view)))
  (assert (= 32 (reduce (fn [_ n] (if (= n 32) (reduced n) :later)) nil run))))

;; A directory with 33 leaves exercises tree growth, path copying and shrinkage.
(let [v (apply vector-of :int (range 1025))
      edited (assoc v 0 -1 32 -2 1024 -3)
      short (pop v)]
  (assert (= [0 32 1024] (mapv v [0 32 1024])))
  (assert (= [-1 -2 -3] (mapv edited [0 32 1024])))
  (assert (= 1023 (peek short)))
  (assert (= v (assoc short 1024 1024))))

(let [v (with-meta (vector-of :byte 2) {:units :bytes})]
  (assert (= (meta v) (meta (assoc v 0 1)) (meta (conj v 3)) (meta (pop v))))
  (assert (nil? (meta (empty v))))
  (doseq [bad [#(vector-of :object) #(vector-of "int") #(vector-of :byte -129)
               #(transient v) #(assoc v 0 128) #(conj (empty v) 128) #(conj (pop v) 128)
               #(conj (subvec v 0 1) 128) #(into v [3 128])]]
    (assert (try (bad) false (catch Exception _ true))))
  (assert (= [2 3] (conj v 3))))

(let [ed (->Eduction (comp (map inc) (take 2)) [0 1 2])]
  (assert (= [1 2] (vec ed) (into [] ed)))
  (assert (= 3 (reduce + 0 ed))))

:vectors-passed
