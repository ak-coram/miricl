(ns core-arrays-check)

;; The casts check an existing array and retain the original storage.
(doseq [[ctor cast store value expected]
        [[boolean-array booleans aset-boolean 0 true]
         [byte-array bytes aset-byte -128 -128]
         [short-array shorts aset-short 300 300]
         [char-array chars aset-char 65 \A]
         [int-array ints aset-int -3.5 -3]
         [long-array longs aset-long 9223372036854775807 9223372036854775807]
         [float-array floats aset-float 1/2 0.5]
         [double-array doubles aset-double 7 7.0]]]
  (let [a (ctor 2) nested (object-array [a])]
    (assert (zero? (alength (ctor 0 (lazy-seq (throw (ex-info "unexpected pull" {})))))))
    (assert (try (ctor 0 :invalid) false (catch Exception _ true)))
    (assert (identical? a (cast a)))
    (assert (nil? (cast nil)))
    (assert (try (cast []) false (catch Exception _ true)))
    (assert (try (cast (object-array 0)) false (catch Exception _ true)))
    (assert (= value (store nested 0 1 value)))
    (assert (= expected (aget a 1)))
    (assert (try (store a -1 value) false (catch Exception _ true)))
    (assert (try (store a 2 value) false (catch Exception _ true)))
    (assert (try (store (object-array 1) 0 value) false (catch Exception _ true)))
    (assert (= value (store a 0 value)))
    (assert (= [expected expected] (vec a)))))

(assert (bytes? (byte-array 0)))
(assert (not-any? bytes? [nil [] (int-array 0) (boolean-array 0) "xy"]))
(assert (try (ints (long-array 1)) false (catch Exception _ true)))

;; A typed store first converts to the named type, then may widen to
;; the array's element type. Rejected writes must leave the slot intact.
(let [a (make-array Long/TYPE 1 1 2)]
  (assert (= 12.5 (aset-byte a 0 0 1 12.5)))
  (assert (try (aset-byte a 0 0 1 128) false (catch Exception _ true)))
  (assert (try (aset-double a 0 0 1 1.0) false (catch Exception _ true)))
  (assert (= 12 (aget a 0 0 1)))
  (assert (= \a (aset-char a 0 0 0 \a)))
  (assert (= 97 (aget a 0 0 0))))

(let [row (object-array [:a false])
      a (to-array-2d [row nil [1 2 3] (int-array [4 5])])]
  (assert (identical? row (aget a 0)))
  (assert (= [[:a false] [] [1 2 3] [4 5]] (mapv vec a)))
  (assert (try (aset a 1 (int-array 1)) false (catch Exception _ true)))
  (aset a 1 (object-array [nil]))
  (aset a 0 0 :b)
  (assert (= :b (aget row 0)))
  (assert (= [nil] (vec (aget a 1)))))

(let [a (int-array [1 2 3]) seen (atom [])
      b (amap (do (swap! seen conj :map) a) i out
          (+ (aget out i) (if (zero? i) 0 (aget out (dec i)))))
      total (areduce (do (swap! seen conj :reduce) b) i acc
              (do (swap! seen conj :init) 10) (+ acc (aget b i)))]
  (assert (= [:map :reduce :init] @seen))
  (assert (= [1 2 3] (vec a)))
  (assert (= [1 3 6] (vec (ints b))))
  (assert (= 20 total)))
(assert (= :start (areduce (int-array 0) i acc :start :unexpected)))

;; Results preserve input order even when a value is false or nil.
(assert (= [] (pcalls) (pvalues)))
(assert (= [:a nil false] (pcalls (constantly :a) (fn [] nil) (fn [] false))))
(let [seen (atom 0)
      results (pvalues (do (swap! seen inc) :first) (do (swap! seen inc) :second))]
  (assert (= [:first :second] results (vec results)))
  (assert (= 2 @seen)))

:arrays-passed
