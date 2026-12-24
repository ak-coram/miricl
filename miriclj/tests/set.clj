(ns set-test
  (:require [clojure.set :as set]))

(assert (set/subset? #{nil false} #{false nil 1}))
(assert (not (set/subset? #{nil} #{false})))
(assert (set/superset? #{1} #{}))
(assert (not (set/superset? #{1} #{1 2})))
(assert (= #{false nil} (set/select #(not (number? %)) #{false nil 1})))
(assert (= {:a false :b nil}
           (set/rename-keys {:a nil :b false} {:a :b :b :a :absent :c})))
(assert (= {nil :a false :b} (set/map-invert {:a nil :b false})))

(let [rows #{{:id 1 :x :a} {:id 1 :x :b} {:id 2 :x :c}}
      names #{{:key 1 :name "one"} {:key 3 :name "three"}}
      matching #{{:id 1 :x :a} {:id 1 :x :b}}
      joined #{{:id 1 :x :a :key 1 :name "one"}
               {:id 1 :x :b :key 1 :name "one"}}]
  (assert (= #{{:id 1} {:id 2}} (set/project rows [:id])))
  (assert (= matching (get (set/index rows [:id]) {:id 1})))
  (assert (= joined (set/join rows names {:id :key})))
  (assert (= joined (set/join names rows {:key :id})))
  (assert (= (set/project joined [:id :name :x])
             (set/join rows (set/rename names {:key :id}))))
  (assert (= #{} (set/join rows #{})))
  (assert (= 6 (count (set/join rows names)))))

true
