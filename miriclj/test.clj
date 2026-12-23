(ns clojure.test
  (:require [clojure.string :as str]))

(def ^:dynamic *load-tests* true)
(def ^:dynamic *test-out* *out*)
(def ^:dynamic *testing-vars* ())
(def ^:dynamic *testing-contexts* ())
(def ^:dynamic ^:private *assertion-location* nil)
(def ^:dynamic *initial-report-counters* {:test 0 :pass 0 :fail 0 :error 0})
(def ^:dynamic *report-counters* nil)

(defmacro with-test-out [& body]
  `(binding [*out* *test-out*] ~@body))

(defn inc-report-counter [k]
  (when *report-counters*
    (dosync (alter *report-counters* update k (fnil inc 0)))))

(defn testing-vars-str [event]
  (let [{:keys [file line]} (merge (meta (first *testing-vars*)) event)]
    (str (map #(:name (meta %)) (reverse *testing-vars*))
         (when file (str " (" file ":" line ")")))))

(defn testing-contexts-str []
  (str/join " " (reverse *testing-contexts*)))

(defmulti ^:dynamic report :type)
(defmethod report :default [event] nil)
(defmethod report :begin-test-ns [event]
  (with-test-out (println "\nTesting" (ns-name (:ns event)))))
(defmethod report :pass [_] (inc-report-counter :pass))

(defn- report-problem [{:keys [type message expected actual] :as event}]
  (inc-report-counter type)
  (with-test-out
    (println (if (= :fail type) "\nFAIL in" "\nERROR in") (testing-vars-str event))
    (when (seq *testing-contexts*) (println (testing-contexts-str)))
    (when message (println message))
    (print "expected: ") (prn expected)
    (print "  actual: ") (prn actual)))

(defmethod report :fail [event] (report-problem event))
(defmethod report :error [event] (report-problem event))
(defmethod report :summary [{:keys [test pass fail error]}]
  (with-test-out
    (println "Ran" test "tests containing" (+ pass fail error) "assertions.")
    (println fail "failures," error "errors.")))

(defn do-report [event]
  (report (if (and *assertion-location* (#{:fail :error} (:type event)))
            (merge *assertion-location* event)
            event)))

(defmacro testing [context & body]
  `(binding [*testing-contexts* (conj *testing-contexts* ~context)] ~@body))

(defmulti assert-expr (fn [_ form] (when (seq? form) (first form))))

(defn assert-any [msg form]
  `(let [actual# ~form]
     (do-report {:type (if actual# :pass :fail) :message ~msg
                 :expected '~form :actual actual#})
     actual#))

(defn assert-predicate [msg form]
  (let [[op & args] form]
    `(let [args# (list ~@args)
           result# (apply ~op args#)
           call# (cons '~op args#)]
       (do-report {:type (if result# :pass :fail) :message ~msg :expected '~form
                   :actual (if result# call# (list '~'not call#))})
       result#)))

(defmethod assert-expr :default [msg form]
  (let [op (when (seq? form) (first form))
        v (when (symbol? op) (resolve op))]
    (if (and v (not (:macro (meta v))) (bound? v) (fn? (var-get v)))
      (assert-predicate msg form)
      (assert-any msg form))))

(defn- assert-thrown [msg form match?]
  (let [[_ exception & args] form
        body (if match? (rest args) args)
        e (gensym "exception")
        ok (if match? `(re-find ~(first args) (ex-message ~e)) true)]
    `(try
       ~@body
       (do-report {:type :fail :message ~msg :expected '~form :actual nil})
       nil
       (catch ~exception ~e
         (do-report {:type (if ~ok :pass :fail) :message ~msg
                     :expected '~form :actual ~e})
         ~e))))

(defmethod assert-expr 'thrown? [msg form] (assert-thrown msg form false))
(defmethod assert-expr 'thrown-with-msg? [msg form] (assert-thrown msg form true))

(defmacro is [form & [msg]]
  `(binding [*assertion-location* ~(select-keys (meta &form) [:file :line :column])]
     (try ~(assert-expr msg form)
       (catch ~'Throwable e#
         (do-report {:type :error :message ~msg :expected '~form :actual e#})
         nil))))

(defn- substitute [bindings form]
  (let [walk #(substitute bindings %)]
    (cond
      (symbol? form) (get bindings form form)
      (seq? form) (apply list (map walk form))
      (vector? form) (mapv walk form)
      (map? form) (into {} (map (fn [[k v]] [(walk k) (walk v)]) form))
      (set? form) (into #{} (map walk form))
      :else form)))

(defmacro are [argv expr & args]
  (let [n (count argv)]
    (when (or (pos? n) (seq args))
      (when (or (zero? n) (empty? args) (not (zero? (mod (count args) n))))
        (throw (ex-info "The number of arguments doesn't match are's binding vector" {:argv argv})))
      (cons 'do (map (fn [row] (list 'clojure.test/is (substitute (zipmap argv row) expr)))
                     (partition n args))))))

(defn test-var [v]
  (when-let [f (:test (meta v))]
    (binding [*testing-vars* (conj *testing-vars* v)]
      (do-report {:type :begin-test-var :var v})
      (inc-report-counter :test)
      (try (f)
           (catch Throwable e
             (do-report {:type :error :message "Uncaught exception outside an assertion"
                         :expected nil :actual e})))
      (do-report {:type :end-test-var :var v}))))

(defmacro with-test [definition & body]
  (if *load-tests*
    `(let [v# ~definition]
       (alter-meta! v# assoc :test (fn [] ~@body))
       v#)
    definition))

(defmacro deftest [n & body]
  (when *load-tests*
    `(with-test (def ~n (fn [] (test-var (var ~n)))) ~@body)))

(defmacro deftest- [n & body]
  `(deftest ~(with-meta n (assoc (meta n) :private true)) ~@body))

(defn use-fixtures [scope & fs]
  (let [key ({:once ::once-fixtures :each ::each-fixtures} scope)]
    (when-not key (throw (ex-info "Expected :once or :each" {:scope scope})))
    (alter-meta! *ns* assoc key fs))
  nil)

(defn compose-fixtures [outer inner]
  (fn [run] (outer #(inner run))))

(defn join-fixtures [fs]
  (reduce compose-fixtures (fn [run] (run)) fs))

(defn test-vars [vars]
  (doseq [[ns vs] (group-by #(:ns (meta %)) vars)]
    (let [once (join-fixtures (::once-fixtures (meta ns)))
          each (join-fixtures (::each-fixtures (meta ns)))]
      (once (fn [] (doseq [v vs] (when (:test (meta v)) (each #(test-var v)))))))))

(defn test-all-vars [ns] (test-vars (vals (ns-interns ns))))

(defn- run-in-ns [ns run]
  (binding [*report-counters* (ref *initial-report-counters*)]
    (do-report {:type :begin-test-ns :ns ns})
    (run)
    (do-report {:type :end-test-ns :ns ns})
    @*report-counters*))

(defn test-ns [namespace]
  (let [ns (the-ns namespace)]
    (run-in-ns ns #(if-let [hook (ns-resolve ns 'test-ns-hook)]
                     (hook)
                     (test-all-vars ns)))))

(defn- summarize [counts]
  (let [summary (assoc counts :type :summary)]
    (do-report summary)
    summary))

(defn run-test-var [v]
  (summarize (run-in-ns (:ns (meta v)) #(test-vars [v]))))

(defmacro run-test [n] `(run-test-var (var ~n)))

(defn run-tests [& namespaces]
  (summarize (reduce #(merge-with + %1 (test-ns %2))
                     *initial-report-counters* (or (seq namespaces) [*ns*]))))

(defn run-all-tests
  ([] (apply run-tests (all-ns)))
  ([pattern] (apply run-tests (filter #(re-matches pattern (name (ns-name %))) (all-ns)))))

(defn successful? [summary]
  (and (zero? (:fail summary 0)) (zero? (:error summary 0))))
