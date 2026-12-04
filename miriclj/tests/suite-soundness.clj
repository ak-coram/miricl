(ns miriclj.test-harness
  (:require [clojure.test :as t]
            [clojure.core-test.portability :as p]))

(def false-var false)
(def class-subject-count (atom 0))
(p/when-var-exists false-var
  (t/deftest mixed
    (t/is (instance? #?(:clj java.lang.Short :cljr System.Int16)
                     (do (swap! class-subject-count inc) (short 0))))
    (t/is (throw (ex-info "assertion error" {})))
    (t/is false)
    (t/is true)
    (throw (ex-info "outside assertion" {}))))
(t/deftest empty nil)
(t/deftest adapter
  (t/is (= 1 @class-subject-count))
  (let [seen (atom [])
        resource (reify java.io.Closeable
                   (close [_] (swap! seen conj :closed)))]
    (t/is (instance? java.io.Closeable resource))
    (t/is (nil? (.close resource)))
    (t/is (= [:closed] @seen)))
  (t/is (= :utf16 (p/string-encoding)))
  (t/is (= [true false] [(p/big-int? 1N) (p/big-int? 1)]))
  (t/is (p/lazy-seq? (lazy-seq nil)))
  (t/is (nil? (p/sleep 0)))
  (let [path (p/temp-filename)]
    (t/is (p/delete-file path))
    (t/is (false? (p/delete-file path))))
  (let [seen (volatile! nil)]
    (t/is (p/thrown? (p/with-temp-file [path]
                       (vreset! seen path)
                       (throw (ex-info "file cleanup" {})))))
    (t/is (string? @seen))
    (t/is (false? (p/delete-file @seen)))))
#?(:cljs (t/deftest foreign (t/is false)))
#_(t/deftest discarded (t/is false))
'(t/deftest quoted (t/is false))
;; Registrations above survive this later load failure.
(undefined-in-test-harness)
