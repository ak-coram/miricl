(ns async-check
  (:require [clojure.core.async :as a]
            [clojure.test :refer [deftest is testing run-tests successful?]]
            [miriclj.threads :as threads]))

(deftest lock-ownership
  (let [lock (threads/make-lock :name "test")]
    (threads/with-lock-held [lock]
      (is (false? @(future (threads/acquire-lock lock :wait false))))
      (is (nil? @(future (threads/with-lock-held [lock :timeout 0] :acquired)))))
    (testing "unwinding releases the lock"
      (is (thrown-with-msg? ExceptionInfo #"fail"
            (threads/with-lock-held [lock] (throw (ex-info "fail" {})))))
      (is (= :ok (threads/with-lock-held [lock :wait false] :ok)))))
  (let [lock (threads/make-recursive-lock)]
    (threads/with-recursive-lock-held [lock]
      (is (true? (threads/acquire-recursive-lock lock)))
      (threads/release-recursive-lock lock)
      (is (false? @(future (threads/acquire-recursive-lock lock :wait false)))))
    (is @(future (threads/with-recursive-lock-held [lock :wait false] true)))))

(deftest callback-waits
  (when (js-available?)
    (let [c (a/chan)
          read-one (fn [] (a/<!! c))
          refused? (fn [op f]
                     (aget (.map #js [0] (fn [& _]
                                          (try (f) false
                                               (catch ExceptionInfo e
                                                 (= op (:op (ex-data e))))))) 0))]
      (testing "a rejected synchronous wait leaves no pending transfer"
        (is (refused? '<!! read-one))
        (is (refused? '>!! #(a/>!! c :lost)))
        (is (refused? 'alts!! #(a/alts!! [c])))
        (is (nil? (a/offer! c :unclaimed)))
        (is (nil? (a/poll! c))))
      (testing "the same helper can park across a timer callback"
        (dotimes [i 20]
          (js/setTimeout (fn [] (a/put! c i) nil) 0)
          (is (= i (read-one))))
        (js/setTimeout (fn [] (a/put! c 43) nil) 0)
        (is (== 43 (js-await ((^:async fn [] (read-one))))))))))

(successful? (run-tests))
