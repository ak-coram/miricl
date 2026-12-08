;; The runner selects the named sections a case needs before loading its guest.
;; Tokens inside double braces are replaced with pinned source or case parameters.

;; @section retained-range
;; Keep the head of the original range after visiting every successor.
(def saved-range
  (let [r (range {{size}})]
    (loop [s (seq r) n 0]
      (if s (recur (next s) (inc n)) (when (= n {{size}}) r)))))

;; @section range-reuse
(defn bench-run [] (reduce + 0 {{input}}))

;; @section expression
(defn bench-run [] {{body}})

;; @section scalar-check
(defn bench-check [result] result)

;; @section map-check
(defn bench-check [result]
  (if (= (count result) 10000)
    (loop [i 0]
      (cond (= i 10000) i
            (= (get result i) (* i i)) (recur (inc i))
            :else -1))
    -1))

;; @section lookup
(def lookup-map
  (loop [i 0 m {}]
    (if (< i {{size}})
      (recur (inc i) (assoc m i (* i i)))
      m)))

;; 4093 is coprime to all three map sizes. Traverse a prebuilt list of keys
;; in a fixed order on every invocation, using a distinct missing default.
(def lookup-keys
  (loop [i 0 keys '()]
    (if (< i {{queries}})
      (recur (inc i) (conj keys (+ {{offset}} (mod (* i 4093) {{size}}))))
      keys)))

(defn bench-run []
  (loop [keys (seq lookup-keys) total 0]
    (if keys
      (recur (next keys) (+ total (get lookup-map (first keys) -1)))
      total)))

;; @section ledger
{{post-transfer}}
(def transfers [[:cash :rail 28] [:cash :hotel 45] [:hotel :cash 10]])
(def journal
  (loop [i 0 book []]
    (if (< i {{entries}})
      (recur (inc i) (conj book (nth transfers (mod i 3))))
      book)))

(defn bench-run []
  (mapv (fn [m] [(:cash m) (:rail m) (:hotel m) (reduce + (vals m))])
        (reductions post-transfer {:cash 100 :rail 0 :hotel 0} journal)))

;; Exact history oracle. Each full three-entry cycle changes the accounts by
;; [-63 28 35]. Partial-cycle offsets follow from the first two transfers.
(defn bench-check [history]
  (if (= (count history) (inc {{entries}}))
    (loop [day 0]
      (if (= day (count history)) day
        (let [cycle (quot day 3) phase (mod day 3)
              cash (- 100 (* 63 cycle) (nth [0 28 73] phase))
              rail (+ (* 28 cycle) (nth [0 28 28] phase))
              hotel (+ (* 35 cycle) (nth [0 0 45] phase))]
          (if (= (nth history day) [cash rail hotel 100])
            (recur (inc day)) -1))))
    -1))

;; @section fingerhut
(def v13 {{strings}})
(defn bench-run [] {{expression}})

;; @section vector-reduce
;; Build without retaining the head of a million-element lazy range.
(def numbers
  (loop [i 0 v []]
    (if (< i 1000000) (recur (inc i) (conj v i)) v)))
(defn bench-run [] (reduce + 0 numbers))

;; @section sequence-walk
(defn bench-run []
  (loop [s (seq (range 1000000)) total 0]
    (if s
      (let [sum (+ total (first s))]
        (recur (next s) sum))
      total)))
