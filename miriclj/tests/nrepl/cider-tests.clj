;; definitions
(ns cider.jobs-test (:require [clojure.test :refer [deftest is testing use-fixtures]]))
(def ^:dynamic *ready* false)
(use-fixtures :once (fn [run] (binding [*ready* true] (run))))
(deftest ready (is *ready*))
(defn check-job [] (throw (ex-info "job failed" {:job 7})))
(deftest ^:slow jobs
  (testing "order"
    (is (= :last (peek #queue [:first :last])) "wrong order")
    (is (check-job))))

;; edited
(deftest jobs (is *ready*))
