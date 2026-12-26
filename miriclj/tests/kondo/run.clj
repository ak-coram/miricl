(ns user (:require [clojure.test :as t]))

(let [{:keys [test pass fail error] :as result}
      (t/run-tests 'clj-kondo.impl.utils-test
                   'clj-kondo.impl.config-test
                   'clj-kondo.impl.parser-test
                   'clj-kondo.impl.linters-test
                   'clj-kondo.impl.macroexpand-test
                   'clj-kondo.impl.types-test
                   'clj-kondo.main-test)]
  (when (or (zero? test) (zero? pass) (pos? fail) (pos? error))
    (throw (ex-info "clj-kondo tests failed" result)))
  :passed)
