(ns reduce-check)

;; Keep the reference traversal independent of reduce, including for maps
;; whose insertion order differs from traversal order.
(defn seq-items [coll]
  (loop [s (seq coll) result []]
    (if s (recur (next s) (conj result (first s))) result)))

;; Replay from the current position, including a shared, already visited tail.
(let [window (subvec [0 1 2 3 4] 1 4)
      m (array-map :a 1 :b nil :c false :d 4)]
  (doseq [xs [(keys m) (vals m)]]
    (assert (and (not (counted? xs)) (not (chunked-seq? xs)))))
  (doseq [xs [(range 11 -7 -3) (range -7 11 3) (seq window) (rseq window)
              (keys m) (vals m)
              (seq "ab🌱c") (seq {:a 1 :b 2 :c 3}) (seq (int-array [3 4 5]))]]
    (let [alias (with-meta xs {:alias true})
          tail (next alias) expected (seq-items tail)]
      (assert (= {:alias true} (meta alias)))
      (assert (nil? (meta tail)))
      (assert (identical? tail (rest xs)))
      (assert (= expected (reduce conj [] (with-meta tail {:view true}))))
      (assert (= expected (reduce conj [] tail)))
      (assert (identical? tail (next xs))))))

;; CONJ preserves a nonempty tail, even when its first item is nil.
(let [tail (with-meta (list nil false) {:tail true})
      xs (with-meta (conj tail :head) {:head true})
      single (conj (empty tail) nil)]
  (assert (= {:tail true} (meta (rest xs)) (meta (next xs))))
  (assert (= [:head nil false] (reduce conj [] (lazy-seq xs))))
  (assert (and (nil? (next single)) (= '() (rest single)))))

;; APPLY can return a prefixed sequence while its original tail is pending.
(let [late (lazy-seq (list false))
      suffix (with-meta (cons nil late) {:owner :source})
      xs (apply (fn [& args] args) :a :b suffix)]
  (assert (identical? suffix (rest (rest xs))))
  (assert (identical? late (rest suffix)))
  (assert (not (realized? late)))
  (assert (= [:a :b nil false] (reduce conj [] xs)))
  (assert (realized? late)))

(let [xs (range -9223372036854775808 9223372036854775807 9223372036854775807)
      seen (atom []) stop (reduced :done)]
  (assert (identical? stop (reduce (fn [_ x]
                                     (swap! seen conj x)
                                     (when (= x -1) (reduced stop))) nil xs)))
  (assert (= [-9223372036854775808 -1] @seen))
  ;; The offset times the stride is wider than a Long.
  (assert (= 9223372036854775806 (nth xs 2) (last xs)))
  (assert (= [-9223372036854775808 -1 9223372036854775806] (reduce conj [] xs))))

(let [xs (range -2147483648 2147483648 4294967295)]
  (assert (= 4611686018427387902 (reduce + 4611686018427387903 xs)))
  (assert (= -4611686018427387903 (reduce - -4611686018427387904 xs))))

(let [xs (range 7 -8 -3) plus +]
  (with-redefs [clojure.core/+ -]
    (assert (= 5 (reduce plus xs)))
    (assert (= 9 (reduce #'clojure.core/+ xs))))
  (assert (= 12 (reduce +' 14 (next xs))))
  (assert (= 16 (reduce -' 14 (next xs)))))

;; The two orders have the same sum, but only one crosses the Long limit.
(let [hi 9223372036854775807 forward (range -1 2) back (range 1 -2 -1)]
  (assert (= "9223372036854775807N" (pr-str (reduce +' hi back)) (pr-str (reduce -' hi forward))))
  (assert (= "9223372036854775807" (pr-str (reduce + hi forward)) (pr-str (reduce - hi back)))))

;; Cross a vector block before overflowing. Cancellation must retain BigInt
;; in either direction, including when subtraction resumes on the wide term.
(let [xs (vec (concat (range 32) [9223372036854775807 -9223372036854775807] (range -31 1)))]
  (assert (= "7N" (pr-str (reduce +' 7 xs)) (pr-str (reduce -' 7 (rseq xs))))))

(let [editing (loop [i 0 m (transient {})]
                (if (= i 40) m (recur (inc i) (assoc! m i (- i)))))
      m (persistent! (-> editing (assoc! "Aa" 10) (assoc! "BB" 11) (dissoc! 3)))
      backwards (fn [x y] (compare y x))
      sm (sorted-map-by backwards 1 :a 3 :c 2 :b)
      ss (sorted-set-by backwards 1 3 2)
      v (with-meta (vec (range 75)) {:tree true})
      window (subvec (subvec v 29 70) 2 37)]
  (doseq [coll [m sm ss window v]]
    (assert (= (seq-items coll) (reduce conj [] coll))))
  (doseq [coll [m sm]]
    (assert (reduce (fn [ok entry] (and ok (map-entry? entry))) true coll))
    (let [source (with-meta coll {:source true})
          result (update-vals source vector)]
      (assert (= {:source true} (meta result)))
      (assert (= (zipmap (keys coll) (map vector (vals coll))) result))))
  (assert (= [3 2 1] (reduce conj [] ss)))
  (doseq [[s prefix] [[(sorted-set 2 3 1) [1 2]] [ss [3 2]]]]
    (let [seen (atom []) stop (reduced :done)]
      (assert (identical? stop (reduce 17 stop (empty s))))
      (assert (identical? stop
                (reduce (fn [acc x]
                          (swap! seen conj x)
                          (if (= x 2) (reduced stop) acc))
                        nil s)))
      (assert (= prefix @seen))))
  (assert (= (seq-items (range 31 66)) (reduce conj [] window)))
  (assert (= window (reduce-kv (fn [items i x]
                                 (assert (= i (count items)))
                                 (conj items x)) [] window)))
  ;; Revisit the first block after crossing into another during reduction.
  (let [xs (rseq window)]
    (assert (= (range 65 30 -1)
               (reduce (fn [items x]
                         (when (= x 63) (assert (= 65 (first xs))))
                         (conj items x)) [] xs)))))

(let [original (with-meta [1] {:original true})
      equal-key '(1)
      members (persistent! (conj! (transient (hash-set original)) equal-key))]
  (assert (identical? original (reduce (fn [_ x] x) nil members))))

;; Growth must preserve both the member seen by reduction and the value
;; returned by lookup after a transient replacement.
(let [original (with-meta 'item {:original true})
      replacement (with-meta original {:updated true})
      source (hash-set original)
      edit (conj! (transient source) replacement)
      members (persistent! (reduce conj! edit (range 40)))]
  (assert (identical? original (get source replacement)))
  (assert (identical? replacement (get members original)))
  (assert (identical? original
            (reduce (fn [acc x] (if (= x replacement) (reduced x) acc)) nil members))))

;; Equal low hash bits can exhaust the scalar index. Compare both build
;; directions, an opaque key added later, and edits through an alias.
(doseq [stride [1 33554432 536870912]]
  (let [ks (mapv #(* stride %) (range 50))
        root (reduce (fn [m k] (assoc m k k)) {} ks)
        mixed (assoc root [1] :one)
        same (persistent! (reduce (fn [m k] (assoc! m k k))
                                  (transient {[1] :one}) (reverse ks)))
        edit (transient mixed)
        alias (assoc! edit (first ks) false)
        entries (vec (seq mixed))]
    (assert (= mixed same))
    (assert (= (hash mixed) (hash same)))
    (assert (= entries (reduce conj [] mixed)
               (reduce-kv (fn [xs k v] (conj xs [k v])) [] mixed)))
    (assert (= :one (get mixed '(1))))
    (assert (identical? edit alias))
    (assert (false? (get edit 0N)))
    (assert (= {[1] :one} (persistent! (reduce dissoc! alias ks))))
    (assert (= (count ks) (count root)))
    (doseq [k ks] (assert (= k (get root k) (get mixed k))))))

;; Hashing a key during removal can grow or freeze the same transient.
(doseq [members? [false true] size [16 64]]
  (let [build (fn [ks]
                (if members? (apply hash-set ks)
                    (apply hash-map (reduce (fn [xs k] (conj xs k k)) [] ks))))
        put! (if members? conj! (fn [m k] (assoc! m k k)))
        remove! (if members? disj! dissoc!)
        closed? (fn [edit] (try (count edit) false (catch IllegalAccessError _ true)))]
    (let [ks (vec (range size)) source (build ks) edit (transient source)
          missing (lazy-seq (put! edit :new) (list :missing))
          result (persistent! (remove! edit missing))]
      (assert (and (realized? missing) (closed? edit)))
      (assert (= (build ks) source))
      (assert (= (build (conj ks :new)) result)))
    ;; Rehashing the missing key can repeat the same nested write.
    ;; The first write replaces the lookup value. Later ones change nothing.
    (let [original (with-meta 'item {:old true})
          replacement (with-meta original {:new true})
          source (build (cons original (range 1 size)))
          edit (transient source)
          missing (lazy-seq
                    (reify clojure.lang.Seqable
                      (seq [_] (put! edit replacement) (list :missing))))
          result (persistent! (remove! edit missing))]
      (assert (identical? original (get source replacement)))
      (assert (identical? replacement (get result original))))
    (let [ks (if (= size 16) [:initial] (vec (range size)))
          source (build ks)
          edit (-> (transient source) (put! [1]) (put! [2]))
          saved (atom nil)
          present (lazy-seq (reset! saved (persistent! edit)) (list 1))]
      (try (remove! edit present) (catch IllegalAccessError _ nil))
      (assert (and (realized? present) (closed? edit)))
      (assert (= (build ks) source))
      (assert (= (build (conj ks [1] [2])) @saved)))))

;; Repeat the same replacement during removal, both at a scalar key
;; and in a hash collision. Distinct NaNs must still replace one another.
(doseq [k [1 "Aa" 0.0 0M]]
  (let [a (parse-double "NaN") b (parse-double "NaN")
        source (assoc (reduce (fn [m i] (assoc m i i)) {} (range 1 18))
                      [:victim] true "BB" :keep 0 :integer k a)
        edit (transient source)
        victim (lazy-seq
                 (reify clojure.lang.Seqable
                   (seq [_] (assoc! edit k b) (list :victim))))
        result (persistent! (dissoc! edit victim))]
    (assert (and (= (hash "Aa") (hash "BB")) (not (identical? a b))))
    (assert (and (get source [:victim]) (identical? a (get source k))))
    (assert (not (contains? result [:victim])))
    (assert (identical? b (get result k)))
    (assert (= :keep (get result "BB")))
    (assert (= :integer (get result 0)))))

(let [x ##NaN]
  (assert (reduce (fn [_ v] (NaN? v)) nil (hash-set x)))
  (assert (reduce (fn [_ entry] (and (NaN? (key entry)) (NaN? (val entry))))
                  nil (hash-map x x))))

(let [x ##NaN
      v (persistent! (-> (transient [:left nil x false nil :stop])
                         (assoc! 4 (get (hash-map :n x) :n))
                         (conj! x)))
      view (subvec (subvec v 1) 1 6)
      item (fn [x] (if (number? x) (NaN? x) x))
      seen (atom []) stop (reduced :done)]
  (assert (= [:left nil true false true :stop true]
             (reduce (fn [acc x] (conj acc (item x))) [] v)))
  (assert (identical? stop
            (reduce-kv (fn [acc i x]
                         (swap! seen conj [i (item x)])
                         (if (= x :stop) (reduced stop) acc))
                       nil view)))
  (assert (= [[0 true] [1 false] [2 true] [3 :stop]] @seen)))

(let [stop (reduced :done)]
  (assert (identical? stop (reduce 17 stop [])))
  (assert (identical? stop (reduce 17 stop nil)))
  (assert (identical? stop (reduce 17 [stop])))
  (assert (identical? stop (reduce 17 (vals (array-map :only stop)))))
  (assert (identical? stop (reduce (fn [] stop) [])))
  (assert (= [:init :only] (reduce vector :init [:only])))
  (doseq [inputs [[nil false :stop :unused] (vals (array-map :a nil :b false :c :stop :d :unused))]]
    (let [seen (atom [])]
      (assert (identical? stop
                (reduce (fn [a x] (swap! seen conj [a x])
                          (if (= x :stop) (reduced stop) x)) :init inputs)))
      (assert (= [[:init nil] [nil false] [false :stop]] @seen)))))

(let [seen (atom [])
      walk (fn [acc x] (swap! seen conj x)
             (let [inner (reduce (fn [_ y] (reduced y)) nil [x :unused])]
               (if (= x 2) (reduced (+ acc inner)) (+ acc inner))))]
  (assert (= 3 (reduce walk 0 [1 2 3])))
  (assert (= [1 2] @seen)))

(defn step [a x]
  (alter-var-root #'step (constantly (fn [sum item] (+ sum (* 10 item)))))
  (+ a x))
(let [original step]
  (doseq [xs [[1 2 3] (range 1 4)]]
    (with-redefs [step original] (assert (= 51 (reduce #'step 0 xs))))
    (with-redefs [step original] (assert (= 6 (reduce original 0 xs))))))

(let [f (fn ([a b] (+ a b)) ([a b c & more] :other))]
  (assert (= 6 (reduce f 0 [1 2 3])))
  (assert (= :other (reduce-kv f 0 [1])))
  (assert (= :done (reduce {:start :next :next :done} :start [1 2]))))

(let [f (fn [acc key & values] (conj acc [key values]))
      owner (reify clojure.lang.IKVReduce
              (kvreduce [_ callback seed] [(identical? f callback) seed]))]
  (assert (= [true :seed] (reduce-kv f :seed owner)))
  (assert (= [[0 '(3)] [1 '(4)]] (reduce-kv f [] [3 4])))
  (assert (= :seed (reduce-kv 17 :seed []))))

;; The first vector key is a zero timeout and the item is the default.
(let [p (promise) v (volatile! :before)]
  (assert (false? (reduce-kv deref p [false])))
  (deliver p :ready)
  (assert (= :ready (reduce-kv deref p [nil])))
  (assert (false? (reduce vreset! v [false])))
  (assert (false? @v)))

(def ^:dynamic *kv-step* nil)
(binding [*kv-step* (fn [_ key item]
                      (var-set #'*kv-step* (fn [acc k v] (reduced [acc k v])))
                      item)]
  (assert (= [3 1 4] (reduce-kv #'*kv-step* nil [3 4 5]))))

(doseq [view [:vector :subvec :seq]]
  (let [a (object-array [0 1 2 3]) v (vec a)
        coll (if (= view :seq) (seq a) (if (= view :subvec) (subvec v 1 3) v))]
    (assert (= (if (= view :subvec) [1 42] [0 1 42 3])
               (reduce (fn [result item]
                         (when (= item 1) (aset a 2 42))
                         (conj result item)) [] coll)))
    (when (not= view :seq)
      (aset a 2 2)
      (assert (= (if (= view :subvec) [[0 1] [1 42]] [[0 0] [1 1] [2 42] [3 3]])
                 (reduce-kv (fn [result i item]
                              (when (= item 1) (aset a 2 42))
                              (conj result [i item])) [] coll))))
    (when (= view :seq)
      (aset a 0 7)
      (assert (= 7 (first coll))))))

;; A saved position in a vector view still reads its live array.
(let [a (object-array [0 1 2 3 4])
      xs (rseq (subvec (vec a) 1 4)) tail (next xs)]
  (assert (= 2 (first tail)))
  (assert (= [3 42 1] (reduce (fn [items x]
                                 (when (= x 3) (aset a 2 42))
                                 (conj items x)) [] xs)))
  (assert (= 42 (first tail)))
  (assert (nil? (nth tail 1 (do (aset a 1 nil) :miss))))
  (assert (nil? (last xs)))
  (aset a 1 false)
  (assert (false? (last tail)))
  (assert (= :miss (nth tail 2 :miss))))

;; Fill a partial tail and cross a tree level in both directions. Keep
;; the original vector and every intermediate result persistent.
(let [seed (with-meta (vec (range -31 0)) {:keep true})
      window (subvec (assoc (vec (range 1100)) 31 false 32 nil) 5 1082)]
  (doseq [xs [window (next (rseq window)) (cons :start (range 3090 -109 -3))]]
    (let [expected (loop [s (seq xs) v seed]
                     (if s (recur (next s) (conj v (first s))) v))
          out (reduce conj seed xs)
          edit (transient seed)]
      (assert (identical? edit (reduce conj! edit xs)))
      (assert (= expected out (persistent! edit)))
      (assert (= (meta seed) (meta out)))))
  (assert (= (range -31 0) seed)))

;; A deferred prefix can freeze the destination before an indexed suffix.
(let [edit (transient [:a]) saved (atom nil)
      xs (cons :b (lazy-seq (reset! saved (persistent! edit)) (range 40)))]
  (assert (try (reduce conj! edit xs) false (catch IllegalAccessError _ true)))
  (assert (= [:a :b] @saved)))

;; The first append detaches the live destination. Later pulls can
;; change the original array without changing the new vector.
(let [a (object-array (range 33))
      seed (with-meta (vec a) {:live true})
      source (lazy-seq (aset a 0 :first)
                       (cons nil (lazy-seq (aset a 0 :later) (list false))))
      out (reduce conj seed source)]
  (assert (identical? seed (reduce conj seed [])))
  (assert (= :later (first seed)))
  (assert (= [:first nil false] [(first out) (out 33) (out 34)]))
  (assert (= (meta seed) (meta out))))

;; A pull can freeze the destination after the previous append. The
;; next step must reject the handle before consuming another item.
(let [edit (transient (vec (range 32))) saved (atom nil)
      pending (lazy-seq (list :unused))
      xs (cons false (lazy-seq (reset! saved (persistent! edit))
                               (cons nil pending)))]
  (assert (try (reduce conj! edit xs) false (catch IllegalAccessError _ true)))
  (assert (= (conj (vec (range 32)) false) @saved))
  (assert (not (realized? pending)))
  (assert (identical? edit (reduce conj! edit []))))

(let [calls (atom 0)
      xs (cons 4 (lazy-seq (swap! calls inc) '(8)))
      tail (rest xs)]
  (assert (= 4 (reduce (fn [_ x] (reduced x)) nil xs)))
  (assert (= 0 @calls))
  (assert (= 12 (reduce + 0 xs)))
  (assert (= 8 (first tail)))
  (assert (= 12 (reduce + 0 xs)))
  (assert (= 1 @calls)))

;; Force closures from separate iterations out of order. Each recursive
;; call must reenter the function that captured its own tag.
(let [tails (loop [tags [:a :b] out []]
              (if (seq tags)
                (let [tag (first tags)
                      walk (fn walk [n]
                             (cons [tag n] (lazy-seq (when (< n 2) (walk (inc n))))))]
                  (recur (next tags) (conj out (rest (walk 0)))))
                out))]
  (assert (= [[:b 1] [:b 2]] (vec (second tails))))
  (assert (= [[:a 1] [:a 2]] (vec (first tails)))))

;; A pull that succeeds before a failed seq conversion stays realized.
;; Each traversal must still ask the returned Seqable for its current view.
(let [events (atom [])
      source (reify clojure.lang.Seqable
               (seq [_] (swap! events conj :seq)
                 (case (count @events)
                   2 (throw (ex-info "retry" {}))
                   3 (list nil)
                   4 (list false)
                   nil)))
      xs (cons :start (lazy-seq (swap! events conj :pull) source))]
  (assert (try (reduce conj [] xs) false (catch ExceptionInfo _ true)))
  (assert (realized? (rest xs)))
  (assert (= [:start nil] (reduce conj [] xs)))
  (assert (= [false] (next xs)))
  (assert (= [:start] (reduce conj [] xs)))
  (assert (= [:pull :seq :seq :seq :seq] @events)))

;; A replacement constructor can return its argument to the caller.
(let [calls (atom 0)
      make (fn [] (lazy-seq [(swap! calls inc)]))
      xs (make)
      f (with-redefs [miriclj.internal/lazy-sequence identity] (make))]
  (assert (= {:saved true} (meta (with-meta f {:saved true}))))
  (assert (try (f :wrong) false (catch :default _ true)))
  (assert (zero? @calls))
  (assert (= [1] (f)))
  (assert (= [2] (reduce conj [] xs)))
  (assert (= 2 (first xs) @calls)))

;; A constructor inside cons may expose the thunk and return an arbitrary
;; Seqable. The returned tail must still pass through ordinary cons.
(let [seen (atom [])
      source (reify clojure.lang.Seqable
               (seq [_] (swap! seen conj :seq) (seq [false nil])))
      make repeat
      xs (with-redefs [miriclj.internal/lazy-sequence
                       (fn [f] (swap! seen conj f) source)]
           (make 2 :head))
      f (first @seen)]
  (assert (= [:head false nil] (reduce conj [] xs)))
  (assert (and (fn? f) (= [f :seq] @seen)))
  (assert (try (f :wrong) false (catch :default _ true)))
  (assert (= :head (first (f)))))

;; Iterate captures its operator before evaluating the callback. A later
;; pull must observe the replacement with the same callback argument.
(let [old iterate seen (atom [])
      replacement (fn [f x] (swap! seen conj f) [:changed x])
      step (fn [x] (alter-var-root #'clojure.core/iterate (constantly replacement)) (inc x))
      xs (old step 1)]
  (with-redefs [clojure.core/iterate old]
    (assert (= 2 (second xs)))
    (assert (empty? @seen))
    (assert (= [1 2 :changed 3] (reduce conj [] (take 5 xs))))
    (assert (= [step] @seen))))

;; Repeatedly selects its recursive operator after calling the producer.
(let [seen (atom [])
      replacement (fn [f] (swap! seen conj f) [nil :done])
      step (fn []
             (alter-var-root #'clojure.core/repeatedly (constantly replacement))
             false)
      xs (repeatedly step)]
  (with-redefs [clojure.core/repeatedly repeatedly]
    (assert (= [false nil :done] (vec xs) (vec xs)))
    (assert (= [step] @seen))))

;; Reductions selects the recursive operator before the step. A replacement
;; receives the unmodified Reduced result and the pending input tail.
(let [old reductions stop (reduced false) pending (lazy-seq (list :unused))
      step (fn [a x]
             (assert (= [3 nil] [a x]))
             (alter-var-root #'clojure.core/reductions (constantly old))
             stop)
      xs (old step 3 (cons nil pending))
      chosen (fn [f result more]
               (assert (identical? old (var-get #'clojure.core/reductions)))
               (assert (and (identical? f step) (identical? result stop) (identical? more pending)))
               [:changed])]
  (assert (and (= 3 (first xs)) (not (realized? (rest xs)))))
  (with-redefs [clojure.core/reductions chosen]
    (assert (= [3 :changed] (reduce conj [] xs) (vec xs))))
  (assert (identical? stop (first (old nil (reduced stop) pending))))
  (assert (not (realized? pending))))

;; Take-while selects its operator after the predicate. Map-indexed
;; retains its lexical recursion and maps only the requested items.
(let [seen (atom []) saved (atom nil)
      input (map-indexed (fn [i x] (swap! seen conj [i x]) x) [false nil :unused])
      chosen (fn [f more] (reset! saved [f more]) [:changed])
      pred (fn [_] (alter-var-root #'clojure.core/take-while (constantly chosen)) 0)
      xs (take-while pred input)]
  (with-redefs [clojure.core/take-while vector clojure.core/map-indexed vector]
    (assert (empty? @seen))
    (assert (= [false :changed] (vec xs)))
    (let [[f more] @saved]
      (assert (and (identical? f pred) (identical? more (rest input)) (not (realized? more))))
      (assert (= [[0 false]] @seen))
      (assert (nil? (first more)))
      (assert (= [[0 false] [1 nil]] @seen)))))

;; Expose the input tail during the indexed callback. A failed pull
;; through the consumer must leave that same tail pending for retry.
(let [seen (atom []) saved (atom nil)
      input (map (fn [x]
                   (swap! seen conj x)
                   (when (= [:head :tail] @seen) (throw (ex-info "retry" {})))
                   x) (list :head :tail :unused))
      alias (with-meta input {:alias true})
      xs (map-indexed (fn [i x] (when (zero? i) (reset! saved (rest alias))) x) input)]
  (assert (= :head (first xs)))
  (let [tail @saved more (rest xs)]
    (assert (and (identical? tail (rest input)) (not (realized? tail)) (= [:head] @seen)))
    (assert (try (first more) false (catch ExceptionInfo _ true)))
    (assert (and (not (realized? more)) (not (realized? tail)) (= [:head :tail] @seen)))
    (assert (= :tail (first more)))
    (assert (and (realized? tail) (identical? (seq tail) (next alias))
                 (= [:head :tail :tail] @seen)))))

;; The constructor can retain individual turns. Reentering an older
;; thunk must leave the other turns' inputs intact.
(let [saved (atom []) events (atom [])
      step (fn [x]
             (swap! events conj x)
             (when (= [3 4] @events)
               (assert (= [4] (vec ((first @saved))))))
             (inc x))]
  (with-redefs [miriclj.internal/lazy-sequence (fn [k] (swap! saved conj k) nil)]
    (assert (= [3] (vec (iterate step 3))))
    (assert (= [4] (vec ((first @saved)))))
    (assert (= [5] (vec ((second @saved))))))
  (with-redefs [clojure.core/iterate vector]
    (assert (= [step 5] ((nth @saved 2))))
    (assert (= [step 6] ((nth @saved 3)))))
  (assert (= [3 4 3 4 5] @events)))

;; Stop on the last item of the first chunk. Only a full replay should
;; realize its pending tail, even when the reduced payload is itself reduced.
(let [inputs (range 65) mapped (atom 0) stop (reduced :done)
      xs (map (fn [x] (swap! mapped inc) x) inputs)]
  (assert (zero? (first xs)))
  (let [n @mapped]
    (assert (< n (count inputs)))
    (assert (identical? stop
              (reduce (fn [_ x] (when (= (inc x) n) (reduced stop))) nil xs)))
    (assert (= n @mapped)))
  (assert (= inputs (reduce conj [] xs)))
  (assert (= (count inputs) @mapped)))

;; A private reduction can realize a link before any caller asks for
;; its sequence. The shared cursor must still project a live tail.
(let [events (atom [])
      source (iterate (fn [x] (swap! events conj x) (inc x)) 4)
      part (rest source)
      alias (with-meta part {:alias true})
      view (lazy-seq (swap! events conj :view) alias)
      current (reify clojure.lang.Seqable
                (seq [_] (swap! events conj :project) (list (count @events))))
      replacement (fn [_ x] (swap! events conj [:replace x]) current)]
  (assert (= 5 (reduce (fn [_ x] (when (number? x) (reduced x))) nil (cons :start view))))
  (let [tail (rest alias)]
    (assert (and (realized? view) (realized? part) (not (realized? tail))))
    (assert (= [:view 4] @events))
    (with-redefs [clojure.core/iterate replacement]
      (assert (= 5 (first (next alias)))))
    (let [head (seq view)]
      (assert (and (identical? head (seq part)) (identical? head (next source))))
      (assert (and (identical? tail (rest head)) (realized? tail)))
      (assert (= 6 (first (next head)))))
    (assert (= [:view 4 5 [:replace 6] :project :project] @events))))

;; The lazy tail can succeed before its Seqable conversion fails. Retry
;; the projection, share the successful result, and keep the raw tail live.
(let [events (atom [])
      source (reify clojure.lang.Seqable
               (seq [_] (swap! events conj :seq)
                 (case (count @events)
                   2 (throw (ex-info "retry" {}))
                   3 (seq {:b 2})
                   nil)))
      tail (lazy-seq (swap! events conj :lazy) source)
      xs (cons (first (seq {:a 1})) tail)
      ks (keys xs)]
  (assert (not (realized? (rest xs))))
  (assert (= :caught (try (reduce conj [] ks) (catch ExceptionInfo e :caught))))
  (assert (realized? tail))
  (assert (= :b (first (next (with-meta ks {})))))
  (assert (= [:a :b] (reduce conj [] ks)))
  (assert (nil? (next xs)))
  (assert (= [:lazy :seq :seq :seq] @events)))

(let [calls (atom 0)
      a (object-array [2 3])
      xs (lazy-seq
           (if (= 1 (swap! calls inc))
             (throw (ex-info "retry" {}))
             (with-meta (seq a) {:live true})))]
  (assert (= :caught (try (reduce + 0 xs) (catch ExceptionInfo e :caught))))
  (assert (not (realized? xs)))
  (assert (= 5 (reduce + 0 xs)))
  (aset a 0 7)
  (assert (= 10 (reduce + 0 xs)))
  (assert (= 2 @calls)))

;; FIRST and NEXT independently ask for the seq behind a deferred cursor.
(let [calls (atom 0)
      inner (reify clojure.lang.Seqable
              (seq [_] (if (= 1 (swap! calls inc)) '(4 5) '(7 8))))
      outer (reify clojure.lang.Seqable
              (seq [_] (lazy-seq inner)))]
  (assert (= [4 8] (reduce conj [] (lazy-seq outer))))
  (assert (= 2 @calls))
  ;; MAP must project FIRST and REST independently before calling its mapper.
  (reset! calls 0)
  (assert (= [[4 2] [8 2]] (reduce conj [] (map (fn [x] [x @calls]) outer)))))

(let [events (atom [])
      xs (reify clojure.lang.Seqable
           (seq [_] (swap! events conj :seq)
             (cons 4 (lazy-seq (swap! events conj :tail) '(8)))))]
  (assert (= 4 (reduce (fn [_ x] (swap! events conj x) (reduced x)) nil xs)))
  (assert (= [:seq 4] @events)))

;; A nested call to a held reduce must pass the shared tail to the current
;; definition. The outer reduction still reads each live slot in turn.
(let [held reduce a (object-array [1 2 3]) xs (seq a) tail (rest xs)
      saved (atom nil)
      step (fn [acc x]
             (when (= x 2)
               (aset a 2 30)
               (with-redefs [clojure.core/reduce vector]
                 (reset! saved (held + xs))))
             (+ acc x))]
  (assert (= 33 (held step xs)))
  (let [[f seed more] @saved]
    (assert (and (identical? + f) (= 1 seed) (identical? tail more)))))

;; The two-argument arity obtains the current reduce before evaluating the
;; seed and tail for its three-argument handoff.
(let [captured reduce fired (atom false)
      xs (reify clojure.lang.Seqable
           (seq [_] (lazy-seq
                     (reset! fired true)
                     (alter-var-root #'clojure.core/reduce (constantly (fn [& args] :late)))
                     '(4 8))))]
  (with-redefs [clojure.core/reduce (fn [_ head tail] [head (first tail)])]
    (assert (= [4 8] (captured + xs)))
    (assert @fired)))

:reduce-passed
