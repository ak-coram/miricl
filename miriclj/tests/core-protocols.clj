(ns core-protocols-check)

;; The built-in reader's nanosecond instants round down across the
;; epoch. The protocol and the public wrapper share this conversion.
(let [before #inst "1969-12-31T23:59:59.999999999Z"
      after #inst "1970-01-01T01:00:00.123456789+01:00"
      implementation (find-protocol-impl Inst before)
      to-ms (find-protocol-method Inst :inst-ms* before)]
  (assert (inst? after))
  (assert (satisfies? Inst before))
  (assert (extends? Inst (class before)))
  (assert (map? implementation))
  (assert (identical? (:inst-ms* implementation) to-ms))
  (assert (= -1 (inst-ms before) (inst-ms* before) (to-ms before)))
  (assert (= 123 (inst-ms after) (inst-ms* after) (to-ms after))))
(doseq [x [nil false 0 "1970-01-01" {}]]
  (assert (false? (inst? x)))
  (assert (nil? (find-protocol-impl Inst x)))
  (assert (nil? (find-protocol-method Inst :inst-ms* x)))
  (assert (try (inst-ms x) false (catch Exception _ true))))

(deftype ClockReading [ms] Inst (inst-ms* [_] ms))
(let [reading (->ClockReading 19)]
  (assert (and (inst? reading) (satisfies? Inst reading) (extends? Inst ClockReading)))
  (assert (= 19 (inst-ms* reading) (inst-ms reading)))
  (assert (identical? reading (find-protocol-impl Inst reading)))
  (assert (nil? (find-protocol-method Inst :inst-ms* reading))))
(let [offset 13 reading (reify Inst (inst-ms* [_] offset))]
  (assert (inst? reading))
  (assert (= 13 (inst-ms reading))))

(defrecord StoredReading [ms])
(assert (not (inst? (->StoredReading 5))))
(extend-type StoredReading
  Inst
  (inst-ms* [reading] (:ms reading)))
(let [reading (->StoredReading 5)]
  (assert (inst? reading))
  (assert (= 5 (inst-ms reading) (inst-ms* reading)
             ((find-protocol-method Inst :inst-ms* reading) reading))))

;; Protocol lookup selects by type. Per-value metadata only overrides
;; invocation and never replaces an installed method in the table.
(defprotocol Measure :extend-via-metadata true (measure [x]))
(defrecord Parcel [weight])
(let [implementation {:measure (fn [x] (:weight x))}
      parcel (->Parcel 42)
      custom (with-meta parcel {`measure (fn [_] :custom)})]
  (extend Parcel Measure implementation)
  (assert (identical? implementation (find-protocol-impl Measure parcel)))
  (assert (= :custom (measure custom)))
  (assert (= 42 ((find-protocol-method Measure :measure custom) custom)))
  (assert (nil? (find-protocol-method Measure :other parcel)))
  (let [old Measure]
    (extend Parcel Measure {:measure (constantly :new)})
    (assert (= 42 ((find-protocol-method old :measure parcel) parcel)))
    (assert (= :new (measure parcel) ((find-protocol-method Measure :measure parcel) parcel))))
  (assert (try (extend Parcel Measure {:measure 0}) false (catch Exception _ true)))
  (assert (= :new (measure parcel))))

(extend-protocol Measure
  nil (measure [_] :nil)
  clojure.lang.IPersistentVector (measure [_] :vector)
  clojure.lang.Object (measure [_] :ordinary))
(doseq [[x expected] [[nil :nil] [[1] :vector] [1 :ordinary] [(->Parcel 2) :new]]]
  (assert (= expected (measure x) ((find-protocol-method Measure :measure x) x))))
(assert (try (find-protocol-impl {} nil) false (catch Exception _ true)))
(assert (try (find-protocol-method nil :x 42) false (catch Exception _ true)))
(assert (= 0 (inst-ms #inst "1970-01-01")))
:protocols-passed
