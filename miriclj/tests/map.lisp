(in-package :miriclj)

(defun check-sequence-library (mode)
  (let ((*current-namespace* "miriclj.sequence-test"))
    (flet ((check (source expected)
             (let ((actual (pr-value (eval-source source :mode mode :file "sequence-test"))))
               (unless (string= actual expected)
                 (error "~A ~A expected ~S, got ~S" mode source expected actual)))))
      (check "((juxt + * vector str) 2 3 4)" "[9 24 [2 3 4] \"234\"]")
      (check "((juxt :fruit :missing) {:fruit :pear})" "[:pear nil]")
      (check "((juxt + vector))" "[0 []]")
      (check "(let [step ((map +) (fn ([] :init) ([r] [:done r]) ([r x] (conj r x))))]
                [(step) (step [0 1]) (step [] 7) (step [0] 1 2 3)])"
             "[:init [:done [0 1]] [7] [0 6]]")
      (check "(map + (range) [1 2] '(10 20 30) [100 200])" "(111 223)")
      (check "(let [late (lazy-seq (throw (ex-info \"unneeded\" {})))
                    xs (apply map + [] (cons [1] late))]
                [(seq xs) (realized? late)])" "[nil false]")
      (check "[(seq (map inc nil)) (count (map inc [])) (seq? (map inc nil))]" "[nil 0 true]")
      (check "(get {(map inc [1 2]) :found} [2 3])" ":found")
      (check "(deftype Callback [] clojure.lang.IFn
                (invoke [_ x] [:invoke x])
                (applyTo [_ args] [:apply (count args)]))
              (let [f (->Callback) j (juxt f)]
                [(first (map f [7])) (j 8) (j 0 1 2 3)
                 (first (map f [0] [1] [2] [3]))])"
             "[[:invoke 7] [[:invoke 8]] [[:apply 4]] [:apply 4]]")
      (check "(def calls 0)
              (let [s (map (fn [x] (def calls (inc calls)) x) (range))]
                [calls (first s) calls (first (with-meta s {})) calls
                 (let [tail (rest s)] [calls (first tail) calls (first (next s)) calls])])"
             "[0 0 1 0 1 [1 1 2 1 2]]")
      ;; A failed stage retries through a metadata alias, reusing the
      ;; successful input position and leaving the next position pending.
      (check "(let [inputs (atom []) attempts (atom 0)
                    base (map (fn [x] (swap! inputs conj x) (inc x)) (range))
                    xs (map (fn [x] (when (= 1 (swap! attempts inc))
                                      (throw (ex-info \"retry\" {}))) x) base)
                    alias (with-meta xs {:shared true})]
                [(try (first xs) (catch ExceptionInfo e :caught))
                 (realized? xs) (realized? base)
                 (first alias) (reduce (fn [_ x] (reduced x)) nil xs)
                 (realized? (rest xs)) @inputs @attempts])"
             "[:caught false true 1 1 false [0] 2]")
      (check "(def ^:dynamic *mapping* nil)
              (binding [*mapping* inc]
                (let [xs (map #'*mapping* '(1 2)) ys (map *mapping* '(1 2))]
                  (first xs)
                  (var-set #'*mapping* dec)
                  [(vec xs) (vec ys)]))"
             "[[2 1] [2 3]]")
      (check "(binding [*mapping* (fn [x] (var-set #'*mapping* dec) (inc x))]
                (let [xs (map #'*mapping* [1 2 3]) ys (map *mapping* [1 2 3])]
                  [(first xs) (vec xs) (vec ys)]))"
             "[2 [2 1 2] [2 3 4]]")
      ;; The entire input chunk survives a later callback failure. The
      ;; failed output chunk retries from the start, even through an alias.
      (check "(let [inputs (atom []) calls (atom [])
                    base (map (fn [x] (swap! inputs conj x) x) [0 1 2])
                    xs (map (fn [x] (swap! calls conj x)
                              (when (= 2 (count @calls)) (throw (ex-info \"retry\" {})))
                              x) base)
                    alias (with-meta xs {:shared true})]
                [(try (first xs) (catch ExceptionInfo e :caught))
                 (realized? xs) @inputs @calls (first alias) @calls
                 (reduce + 0 (rest xs)) @inputs @calls])"
             "[:caught false [0 1 2] [0 1] 0 [0 1 0 1 2] 3 [0 1 2] [0 1 0 1 2]]")
      (check "(let [seen (atom 0)
                    xs (map (fn [x] (swap! seen inc) x) (next (vec (range 34))))
                    stop (reduce (fn [_ x] (reduced x)) nil xs)
                    tail (rest (nthnext xs 30))]
                [stop @seen (realized? tail) (first tail) @seen (last xs) @seen])"
             "[1 31 false 32 33 33 33]")
      (check "(let [tested (atom 0) seen (atom [])
                    input (vec (range 99))
                    kept (filter (fn [x] (swap! tested inc) (>= x 94)) input)
                    xs (map (fn [x] (swap! seen conj x) x) kept)]
                [(chunked-seq? kept) (first xs) @tested @seen
                 (chunked-seq? (seq kept)) (vec xs) @tested @seen])"
             "[false 94 96 [94 95] true [94 95 96 97 98] 99 [94 95 96 97 98]]")
      (check "(let [bad-input (map inc 42) bad-callback (map 42 [1])]
                [(seq (map 42 []))
                 (try (seq bad-input) (catch Exception e :deferred-input))
                 (try (first bad-callback) (catch Exception e :deferred-callback))])"
             "[nil :deferred-input :deferred-callback]")
      :sequence-passed)))
