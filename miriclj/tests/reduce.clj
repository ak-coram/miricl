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
  (assert (= [-9223372036854775808 -1 9223372036854775806] (reduce conj [] xs))))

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
    (assert (reduce (fn [ok entry] (and ok (map-entry? entry))) true coll)))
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

;; Hashing a key during removal can grow or freeze the same transient.
(doseq [members? [false true]]
  (let [build (fn [ks]
                (if members? (apply hash-set ks)
                    (apply hash-map (reduce (fn [xs k] (conj xs k k)) [] ks))))
        put! (if members? conj! (fn [m k] (assoc! m k k)))
        remove! (if members? disj! dissoc!)
        closed? (fn [edit] (try (count edit) false (catch IllegalAccessError _ true)))]
    (let [ks (vec (range 16)) source (build ks) edit (transient source)
          missing (lazy-seq (put! edit :new) (list :missing))
          result (persistent! (remove! edit missing))]
      (assert (and (realized? missing) (closed? edit)))
      (assert (= (build ks) source))
      (assert (= (build (conj ks :new)) result)))
    (let [source (build [:initial])
          edit (-> (transient source) (put! [1]) (put! [2]))
          saved (atom nil)
          present (lazy-seq (reset! saved (persistent! edit)) (list 1))]
      (try (remove! edit present) (catch IllegalAccessError _ nil))
      (assert (and (realized? present) (closed? edit)))
      (assert (= (build [:initial]) source))
      (assert (= (build [:initial [1] [2]]) @saved)))))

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
  (assert (= 42 (first tail))))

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
