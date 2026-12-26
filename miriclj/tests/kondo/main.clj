;; The upstream test-utils/lint! shells out or invokes the JVM CLI. Keep
;; the text-only result shape and the original test expressions instead.
(ns clj-kondo.main-test
  (:require [clojure.test :refer [is deftest testing]]
            [miriclj.kondo :as kondo]
            [clojure.string :as str]))

(defn lint! [text]
  (mapv (fn [[row col _ _ level _ message]]
          {:row row :col col :file "<stdin>" :level (keyword level) :message message})
        (kondo/lint "<stdin>" text)))

(defn regex? [x] (= (type x) (type #"")))

(declare submap?)

(defn assert-submaps [maps result]
  (is (= (count maps) (count result)) (str "Expected " maps ", got " result))
  (doseq [m maps]
    (is (some #(submap? m %) result) (str "No superset of " m " found"))))
