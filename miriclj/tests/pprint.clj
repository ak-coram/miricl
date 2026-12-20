;; previous
[:last {:active true}]

;; pp
(pp)

;; bad-arity
(pp 42)

;; qualified
:previous (clojure.pprint/pp)

;; history
1 2 3 [*1 *2 *3]

;; wrap
(clojure.pprint/pprint {:alpha [10 20 30] :beta [40 50 60]} :right-margin 15)

;; record
(defrecord Parcel [tracking status])
(pprint (->Parcel 42 :shipped) :width 20)

;; simple
(let [v [nil false true :key 'sym "a\nb" 42N 1.20M '(1 2) #{:one} {} []]]
  (= (prn-str v) (with-out-str (pprint v *out* {:width 200N}))))

;; controls
(let [xs [0 [1 [2]] 3]]
  [(= "[0 # ...]" (clojure.pprint/write xs :length 2 :level 1 :stream nil))
   (= "[0 [1 [2]] 3]" (with-out-str (clojure.pprint/write xs)))
   (= "(0 1 ...)" (pprint (range) :length 2 :stream nil))
   (contains? #{"{:one 1 ...}" "{:two 2 ...}"}
              (pprint {:one 1 :two 2} :length 1 :stream nil))
   (= "[#]" (pprint [(lazy-seq (throw (ex-info "forced" {})))] :level 1 :stream nil))
   (= "[:bound]\n" (binding [*1 [:bound]] (with-out-str (pp))))
   (= "[0 [1 [2]] 3]" (pr-str xs))
   (:macro (meta #'pp))
   (= 42 (let [pp inc] (pp 41)))])

;; traversal
(let [calls (atom 0)
      xs (map (fn [x] (swap! calls inc) x) '(1 2 3))
      projections (atom 0)
      source (reify clojure.lang.Seqable
               (seq [_] (swap! projections inc) '(10 20 30)))
      ys (lazy-seq source)]
  (and (= "(1 2 3)\n" (binding [*1 xs] (with-out-str (pp))))
       (= 3 @calls)
       (= "(1 2 3)" (pprint xs :stream nil :realize false))
       (= 3 @calls)
       ;; Measuring and wrapping must share one traversal even when a
       ;; realized wrapper delegates to a live, effectful Seqable.
       (= "(10\n 20\n 30)" (pprint ys :width 5 :stream nil))
       (= 1 @projections)
       (= "(#<lazy>)" (pprint ys :realize false :stream nil))
       (= 1 @projections)))

;; lazy
(let [calls (atom [])
      tail (lazy-seq (swap! calls conj :tail) '(2))
      xs (lazy-seq (swap! calls conj :head) (cons 1 tail))
      show (fn [v] (pprint v :stream nil :realize false))]
  (assert (= "[(#<lazy>)]" (show [xs])))
  (assert (= "(#<lazy>)" (pprint xs {:full true :realize false :stream nil})))
  (assert (= "(...)" (pprint xs :length 0 :stream nil)))
  (assert (and (not (realized? xs)) (empty? @calls)))
  (assert (= "(1 ...)" (pprint xs :length 1 :stream nil)))
  (assert (= "(1 #<lazy>)" (show xs)
             (clojure.pprint/write xs :realize false :full true :stream nil)))
  (assert (and (= [:head] @calls) (not (realized? tail))))
  (assert (= "(1 2)" (pprint xs :full true :stream nil) (show xs)
             (pprint xs :realize true :stream nil) (pr-str xs)))
  (assert (= [:head :tail] @calls))
  (let [empty-xs (lazy-seq nil)
        ys (map inc [1 2 3])]
    (assert (nil? (seq empty-xs)))
    (assert (= "()" (show empty-xs)))
    (assert (= 2 (first ys)))
    (assert (= "(2 3 4 #<lazy>)" (show ys)))
    (assert (not (realized? (rest (rest (rest ys)))))))
  (let [pending (lazy-seq (throw (ex-info "forced" {})))
        ks (keys (cons (first (seq {:k 1})) pending))]
    (assert (= "(:k #<lazy>)" (show ks)))
    (assert (= "(0 #<lazy>)" (show (range))))
    (assert (= "(\"a\" #<lazy>)" (show (re-seq #"." "ab")))))
  :lazy-passed)

;; full
(let [deep (loop [n 10 v 42] (if (zero? n) v (recur (dec n) [v])))
      xs (range 4100)]
  (assert (= (pr-str deep) (pprint deep :full true :stream nil)))
  (assert (= "[#]" (pprint deep :full true :level 1 :stream nil)
             (pprint deep :level 1 :full true :stream nil)))
  (assert (= "(0 1 ...)" (pprint xs :length 2 :full true :stream nil)
             (clojure.pprint/write xs {:full true :length 2 :stream nil})))
  (assert (clojure.string/ends-with? (pprint xs :length 4100 :stream nil) "...)"))
  (assert (clojure.string/ends-with? (pprint xs :full true :stream nil) "4099)"))
  :full-passed)

;; invalid
(every? (fn [options]
          (try (apply pprint [] options) false
               (catch :default e (string? (ex-message e)))))
        [[:length] [:length -1] [:level -1] [:level 1000000] [:width 0] [:width 2.5]
         [:stream 1] [:unknown 1] [:start 2] [{:level false}]
         [:full 1] [:realize nil] [{:realize :yes}] [:js nil] [{:js 1}]])

;; recovery
(pprint :ready)

;; infinite
(pprint (range))
