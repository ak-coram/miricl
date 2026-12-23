(ns ^:miriclj/direct-linking arithmetic-linked)

(def hi 9223372036854775807)
(def lo -9223372036854775808)

(defn same-number? [expected actual]
  (and (= expected actual) (= (class expected) (class actual))))

(assert (same-number? hi (+ (dec hi) 1)))
(assert (same-number? lo (- (inc lo) 1)))
(assert (same-number? 9223372036854775808N (+ hi 1)))
(assert (same-number? -9223372036854775809N (+ lo -1)))
(assert (same-number? -9223372036854775809N (- lo 1)))
(assert (same-number? 9223372036854775808N (- hi -1)))
(assert (same-number? 9223372036854775808N (- lo)))
(assert (same-number? 9223372036854775808N (* lo -1)))
(assert (same-number? 9223372036854775808N (* -1 lo)))
(let [half (long (/ lo 2))]
  (assert (same-number? -13835058055282163712N (* half 3)))
  (assert (same-number? -13835058055282163712N (* 3 half))))
(assert (same-number? 9223372036854775808N (inc hi)))
(assert (same-number? -9223372036854775809N (dec lo)))
(assert (same-number? 9223372036854775808N (abs lo)))
(assert (same-number? 9223372036854775808N (quot lo -1)))
(assert (same-number? 9223372036854775807N (+ hi 1 -1)))
(assert (same-number? 0N (* hi 2 0)))
(assert (same-number? 9223372036854775808N (inc' hi)))
(assert (same-number? -9223372036854775809N (dec' lo)))
(assert (same-number? 9223372036854775808N (*' lo -1)))
(assert (same-number? 9223372036854775808N (-' lo)))
(assert (= [0 1 nil nil] [(+) (*) (+ nil) (* nil)]))

;; Arithmetic after promotion uses one binary64 operation, even when the
;; exact result is too large or too small for a finite nonzero double.
(let [tiny 4.9e-324 large 1.0e308]
  (assert (pos? tiny))
  (assert (= tiny (/ (* tiny 2) 2)))
  (assert (= ##-Inf (/ 1.0 (/ tiny -2))))
  (assert (= ##Inf (+ large large)))
  (assert (= ##-Inf (* large -2)))
  (assert (NaN? (- ##Inf ##Inf)))
  (assert (NaN? (* ##Inf 0)))
  (assert (NaN? (/ 0.0 0.0)))
  (assert (= ##Inf (/ 1.0 (- -0.0 -0.0))))
  (assert (= 9007199254740992.0 (+ 9007199254740993 0.0))))

(let [promoted (inc hi)]
  (assert (same-number? 1/2 (/ promoted 18446744073709551616N)))
  (assert (same-number? 0.5M (+ (- promoted promoted) 0.5M)))
  (assert (same-number? 2M (with-precision 1 :rounding UP (+ (- promoted promoted) 1.1M))))
  (assert (same-number? 2.5 (* 1N 2.5)))
  (assert (NaN? (+ promoted ##NaN)))
  (assert (= ##-Inf (/ 1.0 (* -0.0 promoted))))
  (assert (= lo (aget (long-array [promoted]) 0))))

(defn linked-add [a b] (+ a b))
(defn linked-parity [x] [(even? x) (odd? x)])

(ns arithmetic-check (:require [clojure.core :as c]
                               [arithmetic-linked :refer [hi same-number? linked-add linked-parity]]))
(defn add-pair [a b] (+ a b))
(assert (= [true [1 1 1] [1 1] [7 3] [] [1] 6]
           (with-redefs [clojure.core/= vector clojure.core/mod vector clojure.core/+ vector]
             [(= 1 1) (= 1 1 1) (apply = [1 1]) (mod 7 3) (+) (+ 1) (+ 1 2 3)])))
(defn order-pair [a b] [(< a b) (> a b) (<= a b) (>= a b) (== a b)])
(assert (= [true false true false false] (order-pair -2 1)))
(assert (= [false false true true true] (order-pair 1/2 0.5M) (order-pair -0.0 0.0)))
(assert (= [false false false false false] (order-pair ##NaN 1) (order-pair 1 ##NaN)))
(with-redefs [clojure.core/< vector clojure.core/> vector clojure.core/<= vector
              clojure.core/>= vector clojure.core/== vector]
  (assert (= [true false true false false] (order-pair 2 3)))
  (assert (= [[] [nil] [1 2 3]] [(<) (< nil) (< 1 2 3)])))
(let [seen (atom [])]
  (with-redefs [clojure.core/< <]
    (assert (= true (< (do (swap! seen conj :first)
                           (alter-var-root #'clojure.core/< (constantly vector)) 2)
                       (do (swap! seen conj :second) 3))))
    (assert (= [:first :second] @seen))
    (assert (< 2 3))
    (assert (= [2 3] (#'< 2 3)))))
(let [seen (atom 0)]
  (assert (= true (< (do (swap! seen inc) :ignored))))
  (assert (= 1 @seen)))

(let [signs (fn [x] [(zero? x) (pos? x) (neg? x)])]
  (assert (= [false false true] (signs -1) (signs -1/2)))
  (assert (= [true false false] (signs 0) (signs -0.0)))
  (assert (= [false false false] (signs ##NaN)))
  (with-redefs [clojure.core/pos? vector]
    (assert (= [false true false] (signs hi)))
    (assert (= [hi] (#'pos? hi)))))

(let [big (inc hi) xs [hi big]
      captured (map odd? xs) live (map #'odd? xs)]
  (with-redefs [clojure.core/even? vector clojure.core/odd? vector]
    (assert (= [true false] (linked-parity big)))
    (assert (= [hi] (even? hi) (odd? hi)))
    (assert (= [true false] captured))
    (assert (= [[hi] [big]] live))))

(let [captured + live #'clojure.core/+]
  (assert (same-number? 9223372036854775808N (apply captured [hi 1])))
  (assert (same-number? 9223372036854775807N (reduce captured [hi 1 -1])))
  (assert (same-number? 9223372036854775808N (live hi 1)))
  (assert (same-number? 9223372036854775808N (apply live [hi 1])))
  (with-redefs [clojure.core/+ (fn [a b] [a b])]
    (assert (same-number? 9223372036854775808N (linked-add hi 1)))
    (assert (same-number? 9223372036854775808N (add-pair hi 1)))
    (assert (same-number? 9223372036854775808N (c/+ hi 1)))
    (assert (= [hi 1] (apply live [hi 1]) (let [f +] (f hi 1))))
    (assert (same-number? 9223372036854775808N (+' hi 1)))
    (assert (same-number? 9223372036854775808N (captured hi 1))))
  (let [+ vector]
    (assert (= [hi 1] (+ hi 1)))
    (assert (same-number? 9223372036854775808N (clojure.core/+ hi 1)))))

(with-redefs [clojure.core/inc vector]
  (assert (= :caught (try (eval '(inc 1 2)) (catch :default e :caught))))
  (assert (= [1 2] (#'inc 1 2))))
(let [seen (atom [])]
  (assert (= :caught (try (+ :bad 1 (do (swap! seen conj :last) 2))
                          (catch :default e :caught))))
  (assert (= [:last] @seen)))

;; Evaluate the operator first and each operand exactly once, in order.
(let [seen (atom [])]
  (with-redefs [clojure.core/+ +]
    (assert (= 42 (+ (do (swap! seen conj :first)
                         (alter-var-root #'clojure.core/+ (constantly vector))
                         40)
                     (do (swap! seen conj :second) 2))))
    (assert (= [:first :second] @seen))
    (assert (= 42 (+ 40 2)))
    (assert (= [40 2] (#'+ 40 2)))))
(assert (= 42 (add-pair 40 2)))

(let [original inc'
      caller (with-redefs [clojure.core/inc' vector]
               (let [f (eval '(fn [arg] (clojure.core/inc' (arg))))]
                 (assert (= 42 (f (fn [] 41))))
                 f))]
  (with-redefs [clojure.core/inc' nil]
    (assert (= :caught
               (try (let [g inc']
                      (g (do (alter-var-root #'clojure.core/inc' (constantly original))
                             41)))
                    (catch :default e :caught))))
    (assert (= 42 (caller (fn [] 41))))))

(defprotocol FieldArithmetic (call-field [obj a b]) (replace-op [obj f]))
(deftype FieldOperator [^:unsynchronized-mutable +]
  FieldArithmetic
  (call-field [_ a b] (+ a b))
  (replace-op [_ f] (set! + f)))
(let [obj (->FieldOperator vector)]
  (assert (= [20 22] (call-field obj 20 22)))
  (replace-op obj +)
  (assert (= 42 (call-field obj 20 22))))

(def + vector)
(assert (= [20 22] (+ 20 22)))
(assert (= 42 (c/+ 20 22)))

;; Mark existing core Vars before compiling a caller. These metadata settings
;; also suppress the positional arithmetic lowering in a linked caller.
(ns clojure.core)
(def ^:redef inc')
(def ^:dynamic dec')
(ns arithmetic-linked)
(defn call-marked [x] [(clojure.core/inc' x) (clojure.core/dec' x)])
(binding [clojure.core/dec' vector]
  (with-redefs [clojure.core/inc' str]
    (assert (= ["4" [4]] (call-marked 4)))))
(ns clojure.core)
(def inc')
(def dec')
(ns arithmetic-check)
:arithmetic-passed
