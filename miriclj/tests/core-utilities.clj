(ns core-utilities-check)

;; The hash helpers agree with built-in collections regardless of storage,
;; traversal order for sets and maps, or metadata on a sequential value.
(assert (= (hash []) (hash-ordered-coll '()) (mix-collection-hash 1 0)))
(assert (= (hash #{}) (hash {}) (hash-unordered-coll []) (mix-collection-hash 0 0)))
(assert (= (hash [1]) (mix-collection-hash (+ 31 (hash 1)) 1)))
(assert (= (hash #{1}) (mix-collection-hash (hash 1) 1)))
(let [xs (with-meta [nil false 1N :k [2 3] {:a 1}] {:tag :vector})
      ys (list nil false 1 :k '(2 3) {:a 1})]
  (assert (= (hash xs) (hash ys) (hash-ordered-coll xs) (hash-ordered-coll ys)
             (hash-ordered-coll (map identity xs))))
  (assert (= (hash (set xs)) (hash-unordered-coll xs) (hash-unordered-coll (reverse ys))))
  (assert (= :found (get (hash-map xs :found) ys)))
  (assert (= (hash-combine 17 xs) (hash-combine 17 ys))))
(let [m (sorted-map :a [1 2] :b false :c nil)
      entries [[:c nil] [:a [1 2]] [:b false]]]
  (assert (= (hash m) (hash (into {} entries)) (hash (set entries))
             (hash-unordered-coll m) (hash-unordered-coll (seq m))
             (hash-unordered-coll entries)))
  (assert (= (hash (vec m)) (hash-ordered-coll m)))
  (assert (= (hash-ordered-coll [:a [1 2]]) (hash (find m :a)))))
(let [xs (vec (range 150))]
  (assert (= (hash xs) (hash-ordered-coll (range 150))
             (hash-ordered-coll (subvec (into [-1] xs) 1))))
  (assert (= (hash (set xs)) (hash-unordered-coll (reverse xs)))))
;; An external collection can accumulate a signed 32-bit basis and use
;; the same finalizer as the built-in collections without materializing one.
(let [items [123456789 987654321 -1 0 :k]
      narrow (fn [n] (- (mod (+ n 2147483648) 4294967296) 2147483648))
      ordered (reduce (fn [h x] (narrow (+ (* 31 h) (hash x)))) 1 items)
      unordered (reduce (fn [h x] (narrow (+ h (hash x)))) 0 items)]
  (assert (= (hash items) (mix-collection-hash ordered (count items))))
  (assert (= (hash (set items)) (mix-collection-hash unordered (count items)))))
(let [observed (atom [])
      source (map (fn [x] (swap! observed conj x) x) '(1 2 3))]
  (assert (= (hash [1 2 3]) (hash-ordered-coll source)))
  (assert (= [1 2 3] @observed)))
(doseq [op [#(hash-combine nil 1) #(mix-collection-hash 0 :bad)
            #(mix-collection-hash 2147483648 1) #(hash-ordered-coll 1)
            #(hash-unordered-coll :bad)]]
  (assert (try (op) false (catch Exception _ true))))
(assert (= (hash [1]) (hash-ordered-coll [1])))

(let [title {:tag :title :content ["Hello"]}
      doc {:tag :root :attrs {:foo "skip"} :content [title "!" {:tag :tail}]}]
  (assert (= [doc title "Hello" "!" {:tag :tail}] (xml-seq doc)))
  (assert (= [nil] (xml-seq nil))))

;; miriclj supplies a character stream to with-in-str. The first read
;; happens immediately, while the remainder uses the captured reader.
(assert (= ["alpha" "" "β" "tail"]
           (with-in-str "alpha\r\n\rβ\ntail" (vec (line-seq *in*)))))
(assert (nil? (with-in-str "" (line-seq *in*))))
(with-in-str "one\ntwo\r\nthree\r"
  (let [lines (line-seq *in*)]
    (assert (= "two" (read-line)))
    (with-in-str "other\n"
      (assert (= ["one" "three"] (vec lines)))
      (assert (= "other" (read-line))))
    (assert (nil? (read-line)))))
(assert (try (line-seq nil) false (catch Exception _ true)))
(assert (= ["ok"] (with-in-str "ok\n" (vec (line-seq *in*)))))

(ns utility-referrals.source)
(defn incoming [n] (inc n))
(def unclaimed :available)
(def skip-me :skip)
(def ^:private concealed :private)
(defmacro twice [n] `(+ ~n ~n))

(ns utility-referrals.client)
(assert (nil? (refer 'utility-referrals.source
                     :only '[incoming twice skip-me] :exclude '(skip-me)
                     :rename '{incoming advance twice double-it})))
(assert (= 42 (advance 41) (double-it 21)))
(assert (identical? #'advance #'utility-referrals.source/incoming))
(assert (= #'advance (get (ns-refers *ns*) 'advance) (get (ns-map *ns*) 'advance)))
(assert (not (contains? (ns-interns *ns*) 'advance)))
(assert (nil? (resolve 'incoming)))
(assert (nil? (resolve 'skip-me)))
(assert (nil? (resolve 'unclaimed)))
(assert (nil? (resolve 'concealed)))

;; Reject malformed or conflicting requests before publishing any entry.
(def occupied :local)
(doseq [options [[:only '[unclaimed nonexistent]] [:only '[unclaimed concealed]]
                 [:only '[unclaimed] :rename '{unclaimed occupied}]
                 [:only '[unclaimed twice] :rename '{unclaimed same twice same}]
                 [:only '[incoming] :only '[unclaimed]] [:only 'unclaimed]
                 [:exclude '[other/ns]] [:rename '{incoming other/ns}]
                 [:rename '[unclaimed]] [:unknown []] [:only]]]
  (assert (try (apply refer 'utility-referrals.source options) false
               (catch Exception _ true))))
(assert (try (refer 'utility-referrals.absent) false (catch Exception _ true)))
(assert (nil? (resolve 'unclaimed)))
(assert (nil? (resolve 'same)))
(assert (= :local occupied))
(refer 'utility-referrals.source :exclude '[incoming unclaimed twice])
(assert (= :skip skip-me))
(assert (nil? (resolve 'concealed)))
(refer 'utility-referrals.source :only '[incoming] :rename '{incoming advance})
(assert (= 42 (advance 41)))

(ns utility-referrals.renamed
  (:refer-clojure :exclude [inc] :rename {dec previous}))
(assert (nil? (resolve 'inc)))
(assert (nil? (resolve 'dec)))
(assert (= 42 (previous 43)))
(refer-clojure :only '[inc] :rename '{inc following})
(assert (= 42 (following 41)))
(assert (nil? (resolve 'inc)))
(refer-clojure :only '[inc])
(assert (= 42 (inc 41)))

(ns utility-referrals.restricted
  (:refer-clojure :only [assert = inc dec] :exclude [dec] :rename {inc bump}))
(assert (= 42 (bump 41)))
(assert (= nil (clojure.core/resolve 'inc) (clojure.core/resolve 'dec)
               (clojure.core/resolve 'map)))
(assert (= #'clojure.core/inc (clojure.core/get (clojure.core/ns-refers clojure.core/*ns*) 'bump)))
(clojure.core/ns core-utilities-check)
:utilities-passed
