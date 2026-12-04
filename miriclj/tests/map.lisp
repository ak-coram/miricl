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
      (check "(let [s (map inc 42)]
                (try (seq s) (catch Exception e :deferred-error)))" ":deferred-error")
      :sequence-passed)))
