(ns continuations-check
  (:require [clojure.test :refer [deftest is run-tests successful?]]))

(defn rejected? [op]
  (try (op) false (catch RuntimeException _ true)))

(deftest prompt-arguments
  (doseq [v [#'miriclj/call-with-continuation-prompt
             #'miriclj/suspend-to-prompt #'miriclj/resume-continuation]]
    (is (fn? @v))
    (is (seq (:doc (meta v))))
    (is (= 2 (count (first (:arglists (meta v))))))
    (is (thrown? RuntimeException (apply v [])))
    (is (thrown? RuntimeException (apply v [nil nil nil]))))
  (is (thrown? RuntimeException (miriclj/resume-continuation [] nil)))
  (is (thrown? RuntimeException (miriclj/call-with-continuation-prompt nil identity)))
  (let [ran (atom false)]
    (is (thrown? RuntimeException
          (miriclj/call-with-continuation-prompt (fn [_] (reset! ran true)) false)))
    (is (not @ran)))
  (doseq [form ['(miriclj/prompt-body [p] (let [x (miriclj/suspend-to-prompt q :bad)] x))
                '(miriclj/prompt-body [p]
                   (try (let [x (miriclj/suspend-to-prompt p :bad)] x)
                        (catch Exception _ nil)))]]
    (is (thrown? RuntimeException (macroexpand-1 form))))
  (is (thrown? RuntimeException
        (miriclj/call-with-continuation-prompt
          (miriclj/prompt-body [p]
            (binding [rejected? identity]
              (let [x (miriclj/suspend-to-prompt p :bad)] x)))
          (fn [_ _] :unexpected)))))

(deftest one-value
  ;; A map is an IFn. As the handler it returns the request as the
  ;; missing key's default, abandoning the suspended computation.
  (is (nil? (miriclj/call-with-continuation-prompt {} {})))
  (is (= :ordinary (miriclj/call-with-continuation-prompt
                     (miriclj/prompt-body [p]
                       (let [x (miriclj/suspend-to-prompt p :ordinary)] :unexpected))
                     {})))
  (is (= 42 (miriclj/call-with-continuation-prompt
              (miriclj/prompt-body [p]
                (let [x (miriclj/suspend-to-prompt p :input)] (inc x)))
              (fn [k r] (is (= :input r)) (* 2 (miriclj/resume-continuation k 20))))))
  (doseq [value [nil false [:one nil false]]]
    (is (identical? value
          (miriclj/call-with-continuation-prompt
            (miriclj/prompt-body [p] (let [x (miriclj/suspend-to-prompt p value)] x))
            (fn [k r]
              (is (identical? r value))
              (apply miriclj/resume-continuation [k r])))))))

(def ^:dynamic *x* :root-x)
(def ^:dynamic *y* :root-y)

(deftest resumed-bindings
  (let [events (atom []) checks (atom []) outer *ns*
        inner (create-ns 'prompt.inner) v (intern inner 'only-in-inner 73)]
    (binding [*x* :outer]
      (set-validator! #'*x* (fn [x] (swap! checks conj x) true))
      (try
        (reset! checks [])
        (is (= [:changed :resumer false]
               (miriclj/call-with-continuation-prompt
                 (miriclj/prompt-body [p]
                   (binding [*x* :inner *ns* outer]
                     (try
                       (let [x (miriclj/suspend-to-prompt p
                                 (do (set! *x* :changed) (set! *ns* inner) :read))]
                         (is (identical? v (resolve 'only-in-inner)))
                         (let [result [*x* *y* x]]
                           (set! *y* :updated)
                           result))
                       (finally (swap! events conj [*x* *y* *ns*])))))
                 (fn [k r]
                   (is (= :read r))
                   (is (empty? @events))
                   (is (= [:outer outer] [*x* *ns*]))
                   (binding [*y* :resumer]
                     (let [result (miriclj/resume-continuation k false)]
                       (is (= [:outer :updated outer] [*x* *y* *ns*]))
                       result))))))
        (is (= [:inner :changed] @checks))
        (finally (set-validator! #'*x* nil))))
    (is (= [[:changed :updated inner]] @events))
    (is (= [:root-x :root-y outer] [*x* *y* *ns*]))))

(deftest owner-and-cell-identity
  ;; A future holds the original cell. It must observe later writes and
  ;; still lack permission to update that cell from its own thread.
  (let [go (promise) reader (atom nil) calls (atom 0)]
    (is (= 42
           (miriclj/call-with-continuation-prompt
             (miriclj/prompt-body [p]
               (binding [*x* :inner]
                 (let [x (miriclj/suspend-to-prompt p
                           (reset! reader (future @go [*x* (rejected? #(set! *x* 0))])))]
                   (swap! calls inc)
                   (set! *x* :resumed)
                   x)))
             (fn [k r]
               (is (identical? r @reader))
               (is (thrown? RuntimeException (dosync (miriclj/resume-continuation k 0))))
               (is @(future (rejected? #(miriclj/resume-continuation k 0))))
               (is (zero? @calls))
               (miriclj/resume-continuation k 42)))))
    (deliver go true)
    (is (= 1 @calls))
    (is (= [:resumed true] @@reader))))

(deftest resumed-throw
  (let [error (ex-info "resumed" {}) events (atom [])]
    (is (= :caught
           (miriclj/call-with-continuation-prompt
             (miriclj/prompt-body [p]
               (try (let [x (miriclj/suspend-to-prompt p :throw)] (throw error))
                    (finally (swap! events conj :cleanup))))
             (fn [k _]
               (is (empty? @events))
               (is (identical? error (try (miriclj/resume-continuation k nil)
                                          (catch ExceptionInfo e e))))
               (is (= [:cleanup] @events))
               (is (thrown? RuntimeException (miriclj/resume-continuation k nil)))
               :caught))))
    (is (= [:cleanup] @events))))

(deftest abandonment
  (doseq [override? [false true]]
    (let [error (ex-info "abandoned" {}) events (atom []) stale (atom nil)]
      (is (= (if override? :overridden :discard)
             (try
               (miriclj/call-with-continuation-prompt
                 (miriclj/prompt-body [p]
                   (binding [*x* :inner]
                     (try (let [x (miriclj/suspend-to-prompt p :skip)] (swap! events conj :ran))
                          (finally
                            (is (thrown? RuntimeException (miriclj/resume-continuation @stale nil)))
                            (swap! events conj *x*)
                            (when override? (throw error))))))
                 (fn [k _] (reset! stale k) (is (empty? @events)) :discard))
               (catch ExceptionInfo e (when (identical? e error) :overridden)))))
      (is (= [:inner] @events))
      (is (thrown? RuntimeException (miriclj/resume-continuation @stale nil))))))

(defn use-answer [x] x)
(defn handle-answer [k r]
  (with-redefs [use-answer inc] (miriclj/resume-continuation k r)))

(deftest live-calls
  (let [body (miriclj/prompt-body [p]
               (let [x (miriclj/suspend-to-prompt p 41)] (use-answer x)))
        linked (binding [*compiler-options* {:direct-linking true}]
                 (eval '(fn [p] (miriclj/suspend-to-prompt p 41))))
        linked-body (binding [*compiler-options* {:direct-linking true}]
                      (eval '(miriclj/prompt-body [p]
                               (let [x (miriclj/suspend-to-prompt p 41)] (use-answer x)))))]
    (is (= 42 (miriclj/call-with-continuation-prompt body #'handle-answer)))
    (is (= 41 (miriclj/call-with-continuation-prompt linked-body #'handle-answer)))
    (with-redefs [miriclj/suspend-to-prompt (fn [_ r] (dec r))]
      (is (= 40 (miriclj/call-with-continuation-prompt body #'handle-answer)))
      (is (= 40 (miriclj/call-with-continuation-prompt linked #'handle-answer))))
    (is (thrown? RuntimeException
          (miriclj/call-with-continuation-prompt (fn [p] (body p)) #'handle-answer))))
  ;; The request changes its own operator after the original has been read.
  (with-redefs [miriclj/suspend-to-prompt miriclj/suspend-to-prompt]
    (is (= 42 (miriclj/call-with-continuation-prompt
                (miriclj/prompt-body [p]
                  (let [x (miriclj/suspend-to-prompt p
                            (do (alter-var-root #'miriclj/suspend-to-prompt (constantly vector)) 41))]
                    (inc x)))
                miriclj/resume-continuation)))))

(deftest opaque-call
  (let [events (atom [])]
    (is (= :blocked
           (miriclj/call-with-continuation-prompt
             (fn [p]
               (try (swap! events conj :once)
                    (miriclj/suspend-to-prompt p :opaque)
                    (catch RuntimeException _ :blocked)
                    (finally (swap! events conj :cleanup))))
             (fn [_ _] :unexpected))))
    (is (= [:once :cleanup] @events))))

(successful? (run-tests))
