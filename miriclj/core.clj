(ns miriclj.internal)

;; IFn has independent fixed-arity invoke methods and an applyTo method.
;; map and juxt invoke their callbacks directly for up to three arguments.
(defn invoke-row [f args]
  (let [n (count args)]
    (if (= n 0) (f)
      (if (= n 1) (f (nth args 0))
        (if (= n 2) (f (nth args 0) (nth args 1))
          (if (= n 3) (f (nth args 0) (nth args 1) (nth args 2))
            (apply f args)))))))

(defn check-binding [bindings]
  (if (vector? bindings)
    (if (= 2 (count bindings))
      bindings
      (throw (ex-info "Expected exactly two forms in the binding vector" {:bindings bindings})))
    (throw (ex-info "Expected a binding vector" {:bindings bindings}))))

(defn thread-form [value form last?]
  (if (seq? form)
    (with-meta (if last?
                 (apply list (conj (apply vector form) value))
                 (apply list (first form) value (rest form)))
               (meta form))
    (list form value)))

(defn thread-forms [value forms last?]
  (loop [x value more forms]
    (if more
      (recur (thread-form x (first more) last?) (next more))
      x)))

;; Keep the last step in tail position. Each preceding value has a single
;; binding even when a test skips its transformation.
(defn guarded-thread [value forms last? conditional?]
  (let [stage `stage#]
    (loop [bindings [stage value] more forms]
      (if more
        (let [after (next more)
              step (if conditional?
                     (if after (first after)
                       (throw (ex-info "Expected a test and a threaded form" {})))
                     (first more))
              applied (thread-form stage step last?)
              expr (if conditional?
                     `(if ~(first more) ~applied ~stage)
                     `(if (nil? ~stage) nil ~applied))
              tail (if conditional? (next after) after)]
          (if tail
            (recur (conj bindings stage expr) tail)
            `(let ~bindings ~expr)))
        value))))

(ns clojure.core)

(def ^:dynamic *print-readably* true)
(def ^:dynamic *in* miriclj.internal/standard-input)
(def ^:dynamic *out* miriclj.internal/standard-output)
(def ^:dynamic *err* miriclj.internal/error-output)
(def ^:dynamic *flush-on-newline* true)
(def ^:dynamic *assert* true)
(def ^:dynamic *ns* (find-ns 'user))
(def ^:dynamic *file* nil)
(def ^:dynamic *command-line-args* nil)
(def ^:dynamic *1 nil)
(def ^:dynamic *2 nil)
(def ^:dynamic *3 nil)
(def ^:dynamic *e nil)
(def ^:dynamic *compiler-options* {})
(def ^:dynamic *agent* nil)
(def ^:dynamic *math-context* nil)
(def ^:dynamic *clojure-version*
  {:major 0 :minor 0 :incremental 0 :qualifier miriclj.internal/build-revision})

(defmacro pp "Pretty-print the last REPL result." [] `(pprint *1))

(defmacro when [test & body]
  `(if ~test (do ~@body) nil))

(defmacro when-not [test & body]
  `(if ~test nil (do ~@body)))

(defmacro if-not
  ([test then] `(if ~test nil ~then))
  ([test then else] `(if ~test ~else ~then)))

(defmacro and
  ([] true)
  ([x] x)
  ([x & more] `(let [value# ~x] (if value# (and ~@more) value#))))

(defmacro or
  ([] nil)
  ([x] x)
  ([x & more] `(let [value# ~x] (if value# value# (or ~@more)))))

(defmacro cond [& clauses]
  (when clauses
    (let [more (next clauses)]
      (if more
        `(if ~(first clauses) ~(first more) (cond ~@(next more)))
        (throw (ex-info "cond requires an even number of forms" {}))))))

(defmacro if-let
  ([bindings then] `(if-let ~bindings ~then nil))
  ([bindings then else]
   (let [[pattern expr] (miriclj.internal/check-binding bindings)]
     `(let [value# ~expr]
        (if value# (let [~pattern value#] ~then) ~else)))))

(defmacro when-let [bindings & body]
  (let [[pattern expr] (miriclj.internal/check-binding bindings)]
    `(let [value# ~expr] (if value# (let [~pattern value#] ~@body) nil))))

(defmacro if-some
  ([bindings then] `(if-some ~bindings ~then nil))
  ([bindings then else]
   (let [[pattern expr] (miriclj.internal/check-binding bindings)]
     `(let [value# ~expr]
        (if (nil? value#) ~else (let [~pattern value#] ~then))))))

(defmacro when-some [bindings & body]
  (let [[pattern expr] (miriclj.internal/check-binding bindings)]
    `(let [value# ~expr] (if (nil? value#) nil (let [~pattern value#] ~@body)))))

(defmacro when-first [bindings & body]
  (let [[pattern expr] (miriclj.internal/check-binding bindings)]
    `(when-let [items# (seq ~expr)] (let [~pattern (first items#)] ~@body))))

(defn some? [x] (not (nil? x)))

(defn clojure-version []
  (let [v *clojure-version* i (:incremental v) q (:qualifier v)]
    (str (:major v) "." (:minor v)
         (when i (str "." i))
         (when (seq q) (str "-" q))
         (when (:interim v) "-SNAPSHOT"))))

(defn test [v]
  (if-let [check (:test (meta v))]
    (do (check) :ok)
    :no-test))

(defmacro -> [x & forms]
  (miriclj.internal/thread-forms x forms false))

(defmacro ->> [x & forms]
  (miriclj.internal/thread-forms x forms true))

(defmacro cond-> [x & clauses]
  (miriclj.internal/guarded-thread x clauses false true))

(defmacro cond->> [x & clauses]
  (miriclj.internal/guarded-thread x clauses true true))

(defmacro some-> [x & forms]
  (miriclj.internal/guarded-thread x forms false false))

(defmacro some->> [x & forms]
  (miriclj.internal/guarded-thread x forms true false))

(defmacro lazy-seq [& body]
  `(miriclj.internal/lazy-sequence (fn [] ~@body)))

(defmacro delay [& body] `(miriclj.internal/delay (fn [] ~@body)))
(defmacro future [& body] `(future-call (fn [] ~@body)))
(defmacro locking [x & body] `(miriclj.internal/invoke-with-monitor ~x (fn [] ~@body)))
(defmacro sync [flags & body] `(miriclj.internal/transaction (fn [] ~@body)))
(defmacro dosync [& body] `(sync nil ~@body))

(defmacro while [test & body]
  `(loop [] (when ~test ~@body (recur))))

(defmacro dotimes [bindings & body]
  (if (and (vector? bindings) (= 2 (count bindings)) (symbol? (first bindings)))
    (let [i (first bindings) n (nth bindings 1)]
      `(let [limit# (long ~n)]
         (loop [~i 0]
           (when (< ~i limit#) ~@body (recur (inc ~i))))))
    (throw (ex-info "dotimes requires a vector containing a name and a count" {}))))

(defmacro with-precision [precision & exprs]
  (if (= (first exprs) :rounding)
    (let [mode (first (next exprs))]
      (if (symbol? mode)
        `(miriclj.internal/with-decimal-context ~precision ~(name mode) (fn [] ~@(next (next exprs))))
        (throw (ex-info "Expected a decimal rounding mode symbol" {:mode mode}))))
    `(miriclj.internal/with-decimal-context ~precision "HALF_UP" (fn [] ~@exprs))))

(defmacro with-out-str [& body]
  `(miriclj.internal/capture-output (fn [] ~@body)))

(defmacro time [expr]
  `(let [start# (miriclj.internal/clock-millis)
         result# ~expr
         elapsed# (- (miriclj.internal/clock-millis) start#)]
     (prn (str "Elapsed time: " elapsed# " msecs"))
     result#))

(defmacro with-open [bindings & body]
  (if (vector? bindings)
    (if (seq bindings)
      (if (and (next bindings) (symbol? (first bindings)))
        (let [resource (first bindings)]
          `(let [~resource ~(first (next bindings))]
             (try (with-open ~(vec (next (next bindings))) ~@body)
                  (finally (miriclj.internal/close-resource ~resource)))))
        (throw (ex-info "with-open expects symbol and resource pairs" {})))
      `(do ~@body))
    (throw (ex-info "with-open expects a binding vector" {}))))

(defmacro vswap! [vol f & args]
  `(vreset! ~vol (~f (deref ~vol) ~@args)))

(defn ensure-reduced [x] (if (reduced? x) x (reduced x)))
(defn unreduced [x] (if (reduced? x) (deref x) x))

(defn reduce
  ([f coll]
   (if-let [s (seq coll)]
     (miriclj.internal/reduce-storage-or f s
       (reduce f (first s) (rest s)))
     (f)))
  ([f init coll]
   (miriclj.internal/reduce-storage-or f init coll
     (loop [result init s (seq coll)]
       (if s
         (let [value (f result (first s))]
           (if (reduced? value) (deref value) (recur value (next s))))
         result)))))

(defn completing
  ([f] (completing f identity))
  ([f complete]
   (fn ([] (f)) ([result] (complete result)) ([result x] (f result x)))))

(defn transduce
  ([xform f coll] (transduce xform f (f) coll))
  ([xform f init coll]
   (let [step (xform f)]
     (step (reduce step init coll)))))

(defn into
  ([] [])
  ([to] to)
  ([to from]
   (if (instance? clojure.lang.IEditableCollection to)
     (with-meta (persistent! (reduce conj! (transient to) from)) (meta to))
     (reduce conj to from)))
  ([to xform from]
   (if (instance? clojure.lang.IEditableCollection to)
     (let [m (meta to)
           append (fn ([coll] (with-meta (persistent! coll) m))
                      ([coll item] (conj! coll item)))]
       (transduce xform append (transient to) from))
     (transduce xform conj to from))))

(defn take
  ([n]
   (fn [rf]
     (let [remaining (volatile! n)]
       (fn
         ([] (rf))
         ([result] (rf result))
         ([result input]
          (let [before (deref remaining)
                after (vreset! remaining (dec before))
                value (if (pos? before) (rf result input) result)]
            (if (pos? after) value (ensure-reduced value))))))))
  ([n coll]
   (miriclj.internal/lazy-walk-or take n coll
     (lazy-seq
       (when (pos? n)
         (when-let [s (seq coll)]
           (cons (first s) (take (dec n) (rest s)))))))))

(defn repeat
  ([x]
   (miriclj.internal/lazy-walk-or repeat x
     (cons x (lazy-seq (repeat x)))))
  ([n x]
   (miriclj.internal/lazy-walk-or repeat n x
     (let [n (long n)]
       (if (pos? n)
         (cons x (lazy-seq (repeat (dec n) x)))
         '())))))

(defn ffirst [coll] (first (first coll)))
(defn nfirst [coll] (next (first coll)))
(defn fnext [coll] (first (next coll)))
(defn nnext [coll] (next (next coll)))
(defn second [coll] (first (next coll)))

(defn empty? [coll] (nil? (seq coll)))
(defn not-empty [coll] (when (seq coll) coll))

(defn last [coll]
  (miriclj.internal/last-storage-or coll
    (loop [s coll]
      (let [more (next s)]
        (if more (recur more) (first s))))))

(defn butlast [coll]
  (loop [s (seq coll) result []]
    (let [more (next s)]
      (if more (recur more (conj result (first s))) (seq result)))))

(defn reverse [coll]
  (loop [s (seq coll) result '()]
    (if s
      (let [result (conj result (first s))]
        (recur (next s) result))
      result)))

(defn nthnext [coll n]
  (loop [s (seq coll) n n]
    (if s
      (if (> n 0) (recur (next s) (dec n)) s)
      nil)))

(defn nthrest [coll n]
  (if (> n 0)
    (let [s (nthnext coll n)] (if s s '()))
    coll))

(defn dorun
  ([coll]
   (loop [s (seq coll)]
     (when s (recur (next s)))))
  ([n coll]
   (loop [s (seq coll) n n]
     (when s (when (> n 0) (recur (next s) (dec n)))))))

(defn doall
  ([coll] (dorun coll) coll)
  ([n coll] (dorun n coll) coll))

(defn every? [pred coll]
  (loop [s (seq coll)]
    (if s
      (if (pred (first s)) (recur (next s)) false)
      true)))

(defn some [pred coll]
  (loop [s (seq coll)]
    (when s
      (let [value (pred (first s))]
        (if value value (recur (next s)))))))

(defn not-every? [pred coll] (not (every? pred coll)))
(defn not-any? [pred coll] (not (some pred coll)))

(defn complement [f]
  (fn
    ([] (not (f)))
    ([x] (not (f x)))
    ([x y] (not (f x y)))
    ([x y & args] (not (apply f x y args)))))

(defn constantly [value] (fn [& args] value))

(defn comparator [pred]
  (fn [x y] (if (pred x y) -1 (if (pred y x) 1 0))))

(defn comp
  ([] identity)
  ([f] f)
  ([f g]
   (fn [& args] (f (miriclj.internal/invoke-row g args))))
  ([f g & fs]
   (loop [composed (comp f g) more fs]
     (if more
       (recur (comp composed (first more)) (next more))
       composed))))

(defn concat [& colls]
  (let [step (fn step [coll more]
               (lazy-seq
                 (loop [s (seq coll) more more]
                   (if s
                     (cons (first s) (step (rest s) more))
                     (when more (recur (seq (first more)) (next more)))))))]
    (step (first colls) (next colls))))

(defn zipmap [keys vals]
  (loop [ks (seq keys) vs (seq vals) result {}]
    (if ks
      (if vs
        (let [result (assoc result (first ks) (first vs))]
          (recur (next ks) (next vs) result))
        result)
      result)))

(defn map
  ([f]
   (fn [rf]
     (fn
       ([] (rf))
       ([result] (rf result))
       ([result input] (rf result (f input)))
       ([result input & inputs] (rf result (apply f input inputs))))))
  ;; Realize a chunk at a time when the input supplies one. On scalar
  ;; inputs, evaluate REST before the callback as for a multi-input row.
  ([f coll]
   (miriclj.internal/mapped-sequence-or f coll
     (let [step (fn step [input]
                  (lazy-seq
                    (when-let [s (seq input)]
                      (if (chunked-seq? s)
                        (miriclj.internal/mapped-chunk f s step)
                        (let [x (first s) more (rest s)]
                          (cons (f x) (step more)))))))]
       (step coll))))
  ([f coll & colls]
   (let [step (fn step [inputs]
                (lazy-seq
                  (loop [more (seq inputs) heads [] tails []]
                    (if more
                      (let [s (seq (first more))]
                        (when s
                          (recur (next more) (conj heads (first s)) (conj tails (rest s)))))
                      (cons (miriclj.internal/invoke-row f heads) (step tails))))))]
     (step (cons coll colls)))))

(defn interleave
  ([] '())
  ([coll] (lazy-seq coll))
  ([a b]
   (lazy-seq
     (let [xs (seq a) ys (seq b)]
       (when xs
         (when ys
           (cons (first xs) (cons (first ys) (interleave (rest xs) (rest ys)))))))))
  ([a b & colls]
   (lazy-seq
     (let [ss (map seq (cons a (cons b colls)))]
       (when (every? identity ss)
         (concat (map first ss) (apply interleave (map rest ss))))))))

(defn partial
  ([f] f)
  ([f a]
   (fn ([] (f a)) ([x] (f a x)) ([x y] (f a x y)) ([x y z] (f a x y z))
     ([x y z & args] (apply f a x y z args))))
  ([f a b]
   (fn ([] (f a b)) ([x] (f a b x)) ([x y] (f a b x y)) ([x y z] (f a b x y z))
     ([x y z & args] (apply f a b x y z args))))
  ([f a b c]
   (fn ([] (f a b c)) ([x] (f a b c x)) ([x y] (f a b c x y)) ([x y z] (f a b c x y z))
     ([x y z & args] (apply f a b c x y z args))))
  ([f a b c & more]
   (fn [& args] (apply f a b c (concat more args)))))

(defn not=
  ([x] false)
  ([x y] (not (= x y)))
  ([x y & more] (not (apply = x y more))))

(defn filter
  ([pred]
   (fn [rf]
     (fn ([] (rf)) ([result] (rf result))
       ([result x] (if (pred x) (rf result x) result)))))
  ([pred coll]
   (lazy-seq
     (loop [s (seq coll)]
       (when s
         (if (chunked-seq? s)
           (miriclj.internal/mapped-chunk pred s (fn [more] (filter pred more)) true)
           (let [x (first s)]
             (if (pred x) (cons x (filter pred (rest s))) (recur (next s))))))))))

(defn remove
  ([pred] (filter (complement pred)))
  ([pred coll] (filter (complement pred) coll)))

(defn keep
  ([f]
   (fn [rf]
     (fn ([] (rf)) ([result] (rf result))
       ([result x] (let [value (f x)] (if (nil? value) result (rf result value)))))))
  ([f coll] (filter some? (map f coll))))

(defn map-indexed
  ([f]
   (fn [rf]
     (let [index (volatile! -1)]
       (fn ([] (rf)) ([result] (rf result))
         ([result x] (rf result (f (vswap! index inc) x)))))))
  ([f coll]
   (miriclj.internal/lazy-walk-or map-indexed f coll
     (let [walk (fn walk [index coll]
                  (lazy-seq
                    (when-let [s (seq coll)]
                      (cons (f index (first s)) (walk (inc index) (rest s))))))]
       (walk 0 coll)))))

(defn keep-indexed
  ([f] (comp (map-indexed f) (filter some?)))
  ([f coll] (filter some? (map-indexed f coll))))

(defn filterv [pred coll] (into [] (filter pred) coll))

(defn mapv
  ([f coll] (into [] (map f) coll))
  ([f c1 c2 & colls] (into [] (apply map f c1 c2 colls))))

(defn cat [rf]
  ;; reduce unwraps its result. Preserve the downstream stop for the outer
  ;; reduction when an inner collection produces more than one output.
  (let [step (fn [result x]
               (let [value (rf result x)] (if (reduced? value) (reduced value) value)))]
    (fn ([] (rf)) ([result] (rf result))
      ([result input] (reduce step result input)))))

(defn mapcat
  ([f] (comp (map f) cat))
  ([f coll & colls] (apply concat (apply map f coll colls))))

(defn take-while
  ([pred]
   (fn [rf]
     (fn ([] (rf)) ([result] (rf result))
       ([result x] (if (pred x) (rf result x) (reduced result))))))
  ([pred coll]
   (miriclj.internal/lazy-walk-or take-while pred coll
     (lazy-seq
       (when-let [s (seq coll)]
         (let [x (first s)] (when (pred x) (cons x (take-while pred (rest s))))))))))

(defn drop
  ([n]
   (fn [rf]
     (let [remaining (volatile! n)]
       (fn ([] (rf)) ([result] (rf result))
         ([result x]
          (let [before (deref remaining)]
            (vswap! remaining dec)
            (if (pos? before) result (rf result x))))))))
  ([n coll]
   (lazy-seq
     (loop [n n s (seq coll)]
       (if (and (pos? n) s) (recur (dec n) (next s)) s)))))

(defn drop-while
  ([pred]
   (fn [rf]
     (let [dropping (volatile! true)]
       (fn ([] (rf)) ([result] (rf result))
         ([result x]
          (if (and (deref dropping) (pred x))
            result
            (do (vreset! dropping false) (rf result x))))))))
  ([pred coll]
   (lazy-seq
     (loop [s (seq coll)]
       (if (and s (pred (first s))) (recur (next s)) s)))))

(defn take-last [n coll]
  (loop [s (seq coll) ahead (seq (drop n coll))]
    (if ahead (recur (next s) (next ahead)) s)))

(defn pmap [f coll & colls]
  (let [jobs (if (seq colls)
               (apply map (fn [& args] (future (apply f args))) coll colls)
               (map (fn [x] (future (f x))) coll))
        step (fn step [pending ahead]
               (lazy-seq
                 (if-let [s (seq ahead)]
                   (cons (deref (first pending)) (step (rest pending) (rest s)))
                   (map deref pending))))]
    ;; Start two more futures ahead of the next result, even for infinite inputs.
    (step jobs (drop 2 jobs))))

(defn drop-last
  ([coll] (drop-last 1 coll))
  ([n coll] (map (fn [x _] x) coll (drop n coll))))

(defn take-nth
  ([n]
   (fn [rf]
     (let [index (volatile! -1)]
       (fn ([] (rf)) ([result] (rf result))
         ([result x] (if (zero? (rem (vswap! index inc) n)) (rf result x) result))))))
  ([n coll]
   (lazy-seq
     (when-let [s (seq coll)] (cons (first s) (take-nth n (drop n s)))))))

(defn split-at [n coll] [(take n coll) (drop n coll)])
(defn split-with [pred coll] [(take-while pred coll) (drop-while pred coll)])

(defn cycle [coll]
  (miriclj.internal/lazy-walk-or cycle coll
    (if-let [start (seq coll)]
      (let [walk (fn walk [s]
                   (cons (first s) (lazy-seq (walk (or (next s) start)))))]
        (walk start))
      '())))

(defn repeatedly
  ([f]
   (miriclj.internal/lazy-walk-or repeatedly f
     (lazy-seq (cons (f) (repeatedly f)))))
  ([n f] (take n (repeatedly f))))

(defn iterate [f x]
  (miriclj.internal/lazy-walk-or iterate f x
    (cons x (lazy-seq (iterate f (f x))))))

(defn interpose
  ([sep]
   (fn [rf]
     (let [started (volatile! false)]
       (fn ([] (rf)) ([result] (rf result))
         ([result x]
          (if (deref started)
            (let [value (rf result sep)] (if (reduced? value) value (rf value x)))
            (do (vreset! started true) (rf result x))))))))
  ([sep coll] (drop 1 (interleave (repeat sep) coll))))

(defn partition
  ([n coll] (partition n n coll))
  ([n step coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (let [part (take n s)]
         (when (= n (count part))
           (cons part (partition n step (nthrest s step))))))))
  ([n step pad coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (let [part (take n s)]
         (if (= n (count part))
           (cons part (partition n step pad (nthrest s step)))
           (list (take n (concat part pad)))))))))

(defn partition-all
  ([n]
   (fn [rf]
     (let [pending (volatile! [])]
       (fn
         ([] (rf))
         ([result]
          (let [part (deref pending)]
            (vreset! pending [])
            (rf (if (seq part) (unreduced (rf result part)) result))))
         ([result x]
          (let [part (vswap! pending conj x)]
            (if (= n (count part))
              (do (vreset! pending []) (rf result part))
              result)))))))
  ([n coll] (partition-all n n coll))
  ([n step coll]
   (lazy-seq
     (when-let [s (seq coll)]
       (cons (take n s) (partition-all n step (drop step s)))))))

(defn distinct
  ([]
   (fn [rf]
     (let [seen (volatile! #{})]
       (fn ([] (rf)) ([result] (rf result))
         ([result x]
          (if (contains? (deref seen) x) result
            (do (vswap! seen conj x) (rf result x))))))))
  ([coll]
   (let [walk (fn walk [coll seen]
                (lazy-seq
                  (loop [s (seq coll)]
                    (when s
                      (let [x (first s)]
                        (if (contains? seen x) (recur (next s))
                          (cons x (walk (rest s) (conj seen x)))))))))]
     (walk coll #{}))))

(defn group-by [f coll]
  (reduce (fn [groups x]
            (let [k (f x)] (assoc groups k (conj (get groups k []) x))))
          {} coll))

(defn frequencies [coll]
  (reduce (fn [counts x] (assoc counts x (inc (get counts x 0)))) {} coll))

(defn random-sample
  ([prob] (filter (fn [_] (< (rand) prob))))
  ([prob coll] (filter (fn [_] (< (rand) prob)) coll)))

(defn rand-nth [coll] (nth coll (rand-int (count coll))))

(defn shuffle [coll]
  (when-not (or (sequential? coll) (set? coll))
    (throw (ex-info "shuffle requires a sequential collection or a set" {})))
  (loop [v (into [] coll) n (count v)]
    (if (> n 1)
      (let [i (dec n) j (rand-int n)]
        (recur (assoc v i (nth v j) j (nth v i)) i))
      v)))

(defn reductions
  ([f coll]
   (lazy-seq
     (if-let [s (seq coll)] (reductions f (first s) (rest s)) (list (f)))))
  ([f init coll]
   (miriclj.internal/lazy-walk-or reductions f init coll
     (if (reduced? init) (list (deref init))
       (cons init (lazy-seq
                    (when-let [s (seq coll)] (reductions f (f init (first s)) (rest s)))))))))

(defn sequence
  ([coll] (if (seq? coll) coll (or (seq coll) '())))
  ([xform coll & colls]
   (let [outputs (volatile! [])
         sink (fn ([] nil) ([result] result)
                ([result x] (vswap! outputs conj x) result))
         xf (xform sink)
         input (if colls (apply map vector coll colls) coll)
         advance (fn advance [input]
                   (loop [s (seq input)]
                     (vreset! outputs [])
                     (if s
                       (let [value (if colls (apply xf nil (first s)) (xf nil (first s)))]
                         (if (reduced? value)
                           (do (xf nil) (sequence (deref outputs)))
                           (let [batch (deref outputs)]
                             (if (seq batch)
                               (concat batch (lazy-seq (advance (rest s))))
                               (recur (next s))))))
                       (do (xf nil) (sequence (deref outputs))))))]
     (advance input))))

(defmacro condp [pred expr & clauses]
  (let [p `pred# value `value#
        branch (fn branch [xs]
                 (cond
                   (nil? xs) `(throw (ex-info (str "No matching clause: " ~value) {:value ~value}))
                   (nil? (next xs)) (first xs)
                   (and (= :>> (second xs)) (nnext xs))
                   `(if-let [match# (~p ~(first xs) ~value)]
                      (~(first (nnext xs)) match#)
                      ~(branch (next (nnext xs))))
                   :else `(if (~p ~(first xs) ~value) ~(second xs) ~(branch (nnext xs)))))]
    `(let [~p ~pred ~value ~expr] ~(branch clauses))))

(defmacro case [expr & clauses]
  ;; Only the constants enter the lookup table. The balanced dispatch keeps
  ;; each result expression in tail position and emits it once per clause.
  (let [value `value# id `id#
        branch (fn branch [results lo hi]
                 (if (= (inc lo) hi) (nth results lo)
                   (let [mid (quot (+ lo hi) 2)]
                     `(if (< ~id ~mid)
                        ~(branch results lo mid)
                        ~(branch results mid hi)))))]
    (loop [more clauses table {} results []]
      (if (next more)
        (let [constants (first more) index (count results)
              add (fn [m k]
                    (when (contains? m k)
                      (throw (ex-info "Duplicate case test constant" {:constant k})))
                    ;; Boxed object identity can hit in a map containing NaN.
                    ;; A numeric case comparison can never match that constant.
                    (if (and (float? k) (NaN? k)) m (assoc m k index)))]
          (recur (nnext more)
                 (if (seq? constants) (reduce add table constants) (add table constants))
                 (conj results (second more))))
        (let [default (if more (first more)
                        `(throw (ex-info (str "No matching clause: " ~value) {:value ~value})))
              n (count results)]
          (if (zero? n) `(let [~value ~expr] ~default)
            `(let [~value ~expr ~id (get (quote ~table) ~value ~n)]
               ~(branch (conj results default) 0 (inc n)))))))))

(defmacro doseq [bindings & body]
  (when-not (and (vector? bindings) (even? (count bindings)))
    (throw (ex-info "doseq requires a vector of binding pairs" {:bindings bindings})))
  (let [emit (fn emit [forms again]
               (if forms
                 (let [binding (first forms) input (second forms) tail (nnext forms)]
                   (if (keyword? binding)
                     (case binding
                       :let `(let ~input ~(emit tail again))
                       :when `(if ~input ~(emit tail again) ~again)
                       :while `(when ~input ~(emit tail again))
                       (throw (ex-info "Unknown doseq modifier" {:modifier binding})))
                     (let [cursor `cursor#
                           inner (emit tail `(recur (next ~cursor)))
                           iteration `(loop [~cursor (seq ~input)]
                                        (when ~cursor (let [~binding (first ~cursor)] ~inner)))]
                       (if again `(do ~iteration ~again) iteration))))
                 (if again `(do ~@body ~again) `(do ~@body))))]
    (emit (seq bindings) nil)))

(defn juxt [f & fs]
  (fn [& args]
    (loop [more (cons f fs) result []]
      (if more
        (recur (next more) (conj result (miriclj.internal/invoke-row (first more) args)))
        result))))

(defn set [coll]
  (if (set? coll) (with-meta coll nil) (persistent! (reduce conj! (transient #{}) coll))))

(defn vary-meta [obj f & args]
  (with-meta obj (apply f (meta obj) args)))

(defn select-keys [m ks]
  (loop [s (seq ks) result {}]
    (if s
      (let [entry (find m (first s))]
        (recur (next s) (if entry (conj result entry) result)))
      (with-meta result (meta m)))))

(defn assoc-in [m path value]
  (let [k (first path) more (next path)]
    (assoc m k (if more (assoc-in (get m k) more value) value))))

(defn update-in [m path f & args]
  (let [walk (fn walk [m ks]
               (let [k (first ks) tail (next ks) old (get m k)]
                 (assoc m k (if tail (walk old tail) (apply f old args)))))]
    (walk m path)))

(defn update
  ([m k f] (assoc m k (f (get m k))))
  ([m k f x] (assoc m k (f (get m k) x)))
  ([m k f x y] (assoc m k (f (get m k) x y)))
  ([m k f x y z] (assoc m k (f (get m k) x y z)))
  ([m k f x y z & more] (assoc m k (apply f (get m k) x y z more))))

(defn update-vals [m f]
  (let [init (transient (if (instance? clojure.lang.IEditableCollection m) m {}))]
    (with-meta (persistent! (reduce-kv (fn [acc k v] (assoc! acc k (f v))) init m))
               (meta m))))

(defn merge [& maps]
  (when (some identity maps)
    (reduce (fn [m next-map] (conj (or m {}) next-map)) maps)))

(defn merge-with [f & maps]
  (when (some identity maps)
    (let [add-entry (fn [m entry]
                      (let [k (key entry) v (val entry)]
                        (assoc m k (if (contains? m k) (f (get m k) v) v))))]
      (reduce (fn [m next-map] (reduce add-entry (or m {}) next-map)) maps))))

(defmacro assert
  ([test] (when *assert*
            `(when-not ~test (miriclj.internal/assertion-failed (quote ~test)))))
  ([test message] (when *assert*
                    `(when-not ~test (miriclj.internal/assertion-failed (quote ~test) ~message)))))

(defmacro letfn [specs & body]
  (when-not (vector? specs) (throw (ex-info "letfn requires a vector of functions" {})))
  (let [pairs (mapcat (fn [spec] (let [n (first spec)] [n (cons 'clojure.core/fn spec)])) specs)]
    `(letfn* [~@pairs] ~@body)))

(defmacro declare [& names]
  (cons 'do (map (fn [n] (list 'def (with-meta n (assoc (meta n) :declared true)))) names)))

(defmacro defonce [n value]
  `(let [v# (def ~n)]
     (when-not (miriclj.internal/var-has-root? v#) (def ~n ~value))))

(defn with-bindings* [m f & args]
  (miriclj.internal/invoke-with-bindings m (fn [] (apply f args))))

(defmacro with-bindings [m & body]
  `(miriclj.internal/invoke-with-bindings ~m (fn [] ~@body)))

(defn bound-fn* [f]
  (let [bindings (get-thread-bindings)]
    (fn [& args] (with-bindings bindings (apply f args)))))

(defmacro bound-fn [& fntail] `(bound-fn* (fn ~@fntail)))

(ns miriclj.internal)
(defn var-bindings-form [bindings]
  (when-not (and (vector? bindings) (even? (count bindings)))
    (throw (ex-info "Expected a vector of Var/value pairs" {:bindings bindings})))
  (loop [more (seq bindings) pairs []]
    (if more
      (recur (nnext more) (conj pairs (list 'var (first more)) (second more)))
      (cons 'clojure.core/array-map pairs))))
(ns clojure.core)

(defmacro binding [bindings & body]
  `(with-bindings ~(miriclj.internal/var-bindings-form bindings) (try ~@body)))

(defmacro with-redefs [bindings & body]
  `(with-redefs-fn ~(miriclj.internal/var-bindings-form bindings) (fn [] ~@body)))

(defn simple-ident? [x] (and (ident? x) (nil? (namespace x))))

(defn tree-seq [branch? children root]
  (let [walk (fn walk [node]
               (lazy-seq (cons node (when (branch? node) (mapcat walk (children node))))))]
    (walk root)))

(defn flatten [x]
  (remove sequential? (rest (tree-seq sequential? seq x))))

(defmacro for [bindings body]
  (when-not (and (vector? bindings) (seq bindings) (even? (count bindings)))
    (throw (ex-info "for requires binding pairs" {:bindings bindings})))
  (let [emit (fn emit [forms]
               (let [binding (first forms) input (second forms)
                     iter `iter# src `src# cursor `cursor#
                     more `(rest ~cursor)
                     tail `(~iter ~more)
                     skip `(recur ~more)
                     mods (fn mods [xs]
                            (if (seq xs)
                              (let [op (first xs) arg (second xs)]
                                (if (keyword? op)
                                  (case op
                                    :let `(let ~arg ~(mods (nnext xs)))
                                    :when `(if ~arg ~(mods (nnext xs)) ~skip)
                                    :while `(when ~arg ~(mods (nnext xs)))
                                    (throw (ex-info "Unknown for modifier" {:modifier op})))
                                  `(if-let [inner# (seq ~(emit xs))]
                                     (concat inner# ~tail)
                                     ~skip)))
                              `(cons ~body ~tail)))]
                 (when (keyword? binding)
                   (throw (ex-info "for requires a binding before its modifiers" {})))
                 `((fn ~iter [~src]
                     (lazy-seq
                       (loop [~src ~src]
                         (when-let [~cursor (seq ~src)]
                           (let [~binding (first ~cursor)] ~(mods (nnext forms)))))))
                   ~input)))]
    (emit (seq bindings))))

(ns miriclj.internal)
(defn predicate-row [pred items]
  (loop [s (seq items) last-value nil]
    (if s
      (let [value (pred (first s))]
        (if value value (recur (next s) value)))
      last-value)))

(defn predicate-rows [preds items]
  (loop [s (seq preds) last-value nil]
    (if s
      (let [value (predicate-row (first s) items)]
        (if value value (recur (next s) value)))
      last-value)))

(ns clojure.core)
(defn every-pred [p & ps]
  (let [preds (cons p ps) many? (seq (drop 3 preds))]
    (fn [& args]
      ;; As in some-fn, test the fixed arguments in predicate order.
      (let [head (take 3 args) tail (drop 3 args)]
        (and (every? (fn [pred] (every? pred head)) preds)
             (if many?
               (every? (fn [pred] (every? pred tail)) preds)
               (every? (fn [x] (every? (fn [pred] (pred x)) preds)) tail)))))))

(defn some-fn [p & ps]
  (let [preds (cons p ps) many? (seq (drop 3 preds))]
    (fn [& args]
      (when args
        (let [value (miriclj.internal/predicate-rows preds (take 3 args))]
          (if value value
            (if-let [more (seq (drop 3 args))]
              (if many?
                (some (fn [pred] (some pred more)) preds)
                (some (fn [x] (some (fn [pred] (pred x)) preds)) more))
              (if many? nil value))))))))
(defn simple-symbol? [x] (and (symbol? x) (nil? (namespace x))))
(defn simple-keyword? [x] (and (keyword? x) (nil? (namespace x))))
(defn qualified-ident? [x] (and (ident? x) (some? (namespace x))))
(defn qualified-symbol? [x] (and (symbol? x) (some? (namespace x))))
(defn qualified-keyword? [x] (and (keyword? x) (some? (namespace x))))

(defn run! [proc coll]
  (reduce (fn [_ x] (proc x)) nil coll)
  nil)

(defmacro comment [& body] nil)

(defmacro defn- [n & decls]
  (cons 'clojure.core/defn (cons (with-meta n (assoc (meta n) :private true)) decls)))

(defmacro as-> [expr n & forms]
  (reduce (fn [value form] `(let [~n ~value] ~form)) expr forms))

(defmacro this-as [binding & body]
  `(let [~binding (miriclj.internal/javascript-this)] ~@body))

(defmacro doto [expr & forms]
  (let [v `value#]
    `(let [~v ~expr] ~@(map (fn [form] (miriclj.internal/thread-form v form false)) forms) ~v)))

(defn fnil
  ([f x]
   (fn [a & args] (apply f (if (nil? a) x a) args)))
  ([f x y]
   (fn [a b & args] (apply f (if (nil? a) x a) (if (nil? b) y b) args)))
  ([f x y z]
   (fn ([a b] (f (if (nil? a) x a) (if (nil? b) y b)))
       ([a b c & args] (apply f (if (nil? a) x a) (if (nil? b) y b) (if (nil? c) z c) args)))))

(ns user)

(ns clojure.core)

(def ^:private global-hierarchy (make-hierarchy))

(defmacro defmulti [multi-name & declaration]
  (let [doc (when (string? (first declaration)) (first declaration))
        tail (if doc (next declaration) declaration)
        attrs (when (map? (first tail)) (first tail))
        tail (if attrs (next tail) tail)
        dispatch (first tail)
        options (apply hash-map (next tail))
        attrs (merge (meta multi-name) attrs (when doc {:doc doc}))
        n (with-meta multi-name attrs)
        hierarchy (get options :hierarchy (list 'var 'clojure.core/global-hierarchy))]
    (when-not (and (symbol? multi-name) tail
                   (every? #{:default :hierarchy} (keys options)))
      (throw (ex-info "Invalid defmulti declaration" {:name multi-name :options options})))
    `(let [v# (def ~n)]
       (when-not (and (miriclj.internal/var-has-root? v#)
                      (instance? ~'clojure.lang.MultiFn (deref v#)))
         (def ~n (miriclj.internal/new-multifn ~(name n) ~dispatch
                                                ~(get options :default :default) ~hierarchy))))))

(defmacro defmethod [multi dispatch & fn-tail]
  `(miriclj.internal/add-method ~multi ~dispatch (fn ~@fn-tail)))

(ns clojure.pprint)

(defmacro pp "Pretty-print the last REPL result." [] `(pprint *1))

(ns clojure.set)

(defn union
  ([] #{})
  ([s] s)
  ([s other]
   (if (< (count s) (count other)) (into other s) (into s other)))
  ([s other & more]
   ;; Start with the last largest set, then preserve input order for ties
   ;; between equal elements absent from that set.
   (let [sets (cons s (cons other more))
         base (reduce (fn [a b] (if (> (count a) (count b)) a b)) sets)]
     (reduce (fn [result items] (if (identical? base items) result (into result items)))
             base sets))))

(defn intersection
  ([s] s)
  ([s other]
   (if (> (count s) (count other))
     (intersection other s)
     (reduce (fn [result x] (if (contains? other x) result (disj result x))) s s)))
  ([s other & more]
   (reduce intersection (intersection s other) more)))

(defn difference
  ([s] s)
  ([s other]
   (if (< (count s) (count other))
     (reduce (fn [result x] (if (contains? other x) (disj result x) result)) s s)
     (reduce disj s other)))
  ([s other & more]
   (reduce difference (difference s other) more)))

(defn select [pred s]
  (reduce (fn [result x] (if (pred x) result (disj result x))) s s))

(defn subset? [s other]
  (and (<= (count s) (count other)) (every? #(contains? other %) s)))

(defn superset? [s other] (subset? other s))

(defn project [rel ks]
  (into #{} (map #(select-keys % ks)) rel))

(defn rename-keys [m kmap]
  ;; Read every value from the original map so keys can swap places.
  (reduce (fn [result entry]
            (let [k (key entry)]
              (if (contains? m k) (assoc result (val entry) (get m k)) result)))
          (reduce dissoc m (keys kmap)) kmap))

(defn rename [rel kmap]
  (into #{} (map #(rename-keys % kmap)) rel))

(defn map-invert [m]
  (reduce (fn [result entry] (assoc result (val entry) (key entry))) {} m))

(defn index [rel ks]
  (reduce (fn [result row]
            (let [k (select-keys row ks)]
              (assoc result k (conj (get result k #{}) row))))
          {} rel))

(defn join
  ([xrel yrel]
   (let [ks (intersection (set (keys (first xrel))) (set (keys (first yrel))))]
     (join xrel yrel (zipmap ks ks))))
  ([xrel yrel kmap]
   (let [small-x (<= (count xrel) (count yrel))
         mapping (if small-x (map-invert kmap) kmap)
         lookup (index (if small-x xrel yrel) (vals mapping))
         ks (keys mapping)]
     (reduce (fn [result row]
               (let [k (rename-keys (select-keys row ks) mapping)]
                 (reduce (fn [out match] (conj out (merge match row)))
                         result (get lookup k))))
             #{} (if small-x yrel xrel)))))

(ns miriclj)

(defmacro prompt-body
  "Closed producer with a single let-bound suspension. Optionally enclose
   the let in try/finally, then binding. Other code runs as ordinary calls."
  [params body]
  (let [p (when (vector? params) (first params))
        bound? (and (list? body) (= 'binding (first body)))
        bindings (when bound? (second body))
        region (if bound? (nth body 2 nil) body)
        protected? (and (list? region) (= 'try (first region)))
        cleanup (when protected? (nth region 2 nil))
        site (if protected? (second region) region)
        pair (when (and (list? site) (= 'let (first site))) (second site))
        x (when (vector? pair) (first pair))
        call (when (vector? pair) (second pair))]
    (when-not (and (simple-symbol? p) (not= p '&) (= 1 (count params))
                   (or (not bound?) (and (= 3 (count body)) (vector? bindings)))
                   (or (not protected?) (and (= 3 (count region)) (list? cleanup)
                                             (= 'finally (first cleanup))))
                   (simple-symbol? x) (not= x '&) (not= p x) (= 2 (count pair))
                   (list? call) (= 3 (count call))
                   (= 'miriclj/suspend-to-prompt (first call)) (= p (second call)))
      (throw (ex-info "Expected a direct let-bound suspension, optionally inside binding and try/finally" {})))
    ;; Evaluate the binding initializers first, then the operator and its
    ;; request. No Clojure invocation remains active at the point of parking.
    `(miriclj.internal/closed-producer
       ~(when bound? `(fn [~p] ~(miriclj.internal/var-bindings-form bindings)))
       (fn [~p] [~(first call) ~(nth call 2)])
       (fn [~p ~x] (try (do ~@(nnext site))))
       ~(when protected? `(fn [~p] (try (do ~@(next cleanup))))))))

(ns user)
