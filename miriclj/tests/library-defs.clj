(ns batch.defs (:require [clojure.test :refer [deftest is use-fixtures]]))

;; The compiled initializer must attach fixtures to this namespace.
(def ^:dynamic *jobs* nil)
(use-fixtures :once (fn [run] (binding [*jobs* '#queue [:first :second]] (run))))
(deftest queued-jobs
  (is (= "#queue [:second :third]" (pr-str (conj (pop *jobs*) :third)))))

(defn target [x] [:first x])
(defmacro call-target [x] `(target ~x))
(defn ^:redef open-target [] :original)
(def held '[:batch/held 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15
            16 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 :batch/held])
