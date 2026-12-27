(let [obj js/miricljInteropTest
      sum (.sum obj (js/miricljInteropTest.argument))
      url (js/URL. "https://example.test/?fruit=pear")
      data #js {:label "before" "items" #js [2 3]}
      callback (fn [n] (+ n 2))]
  [(= 42 sum)
   (instance? js/Array #js [])
   (not (instance? js/Array []))
   (instance? js/URL url)
   (not (instance? js/URL nil))
   (try (throw (js/Error. "probe"))
        (catch js/Error e (= "probe" (.-message e))))
   (try (js/JSON.parse "{") false
        (catch js/TypeError e false)
        (catch js/SyntaxError e (instance? js/Error e)))
   (try (.fail obj) false
        (catch :default e (instance? js/TypeError (ex-cause e))))
   (try (throw (ex-info "clj" {})) false
        (catch js/SomeUnboundGlobal e false)
        (catch ExceptionInfo e (= "clj" (ex-message e))))
   (= "pear" (.get (.-searchParams url) "fruit"))
   (= "after" (set! (.-label data) "after"))
   (= "after" (.-label data))
   (= 2 (.-length (.-items data)) (alength (.-items data)))
   (= 3 (aget data "items" 1))
   (= "[#object[js/Object] #object[js/Array 2] #object[js/Uint8Array 4096] #object[js/Function]]"
      (pr-str [data (.-items data) (js/Uint8Array. 4096) js/Math.sqrt]))
   (= "[nil false 42N #js/undefined \"after\"]"
      (pr-str [(.echo obj nil) (.echo obj false) (.echo obj 42N) (.-missing data) (.-label data)]))
   (let [show js-pprint
         written (with-out-str (show data :width 60))
         doc (:doc (meta #'js-pprint))]
     (and (string? doc)
          (= written (with-out-str (clojure.core/js-pprint data *out* {:width 60N})))
          (= written (with-out-str (pprint data :js true :right-margin 60)))
          (clojure.string/includes? written "\"after\"")
          (clojure.string/includes? written "#js [2 3]")))
   (let [items (.-items data)
         xs {:items items}]
     (and (= (pr-str xs) (pprint xs :js false :stream nil)
             (pprint xs :full true :js false :stream nil)
             (pprint xs :js false :full true :stream nil))
          (= "{:items #js [2 3]}\n" (with-out-str (pprint xs))
             (with-out-str (pprint xs *out* {:js true})))
          (= "{:items #js [2 3]}" (clojure.pprint/write xs :stream nil)
             (clojure.pprint/write xs :full true :stream nil))
          (= "{:items #js [2 ...]}" (pprint xs :length 1 :full true :stream nil))
          (= "[#js [...]]" (pprint [items] :full true :level 1 :stream nil))
          (= "[#js [2 3] (#<lazy>)]"
             (pprint [items (lazy-seq (throw (ex-info "forced" {})))]
                     :full true :realize false :stream nil))))
   (try (js-pprint) false (catch :default e true))
   (try (js-pprint [1 2]) false (catch :default e true))
   (every? (fn [options]
             (try (apply js-pprint data options) false
                  (catch :default e (string? (ex-message e)))))
           [[:level] ["width" 80] [:width 0] [:level -1] [:length 2.5]
            [:hidden nil] [:full 1] [:prototype "true"] [:string-length -1]
            [:start 9007199254740992N] [:stream *out*] [:realize false] [:js true] [:bogus 2]
            [{:length true}] [{:width 80} :full true]])
   (clojure.string/includes? (with-out-str (js-pprint (.-items data) :start 1)) "... 3")
   (let [make (fn [] #js {:label "before" "label" "after" :seen false :value nil})
         left (make) right (make)
         field (js/Object.getOwnPropertyDescriptor right "label")]
     (set! (.-label left) "changed")
     (and (not (identical? left right)) (= "after" (.-label right))
          (.-writable field) (.-enumerable field) (.-configurable field)
          (false? (.-seen right)) (identical? nil (.-value right))))
   (let [prototype (js/Object.defineProperty #js {} "score" #js {:value 0})
         child #js {:__proto__ prototype :score 42}
         field (js/Object.getOwnPropertyDescriptor child "score")]
     (and (identical? prototype (js/Object.getPrototypeOf child))
          (not (js/Object.hasOwn child "__proto__"))
          (= 0 (.-score prototype)) (= 42 (.-value field))
          (.-writable field) (.-enumerable field) (.-configurable field)))
   (let [make (fn [] '#js {"__proto__" nil :nested #js {:score 42}})
         left (make) right (make)]
     (and (identical? nil (js/Object.getPrototypeOf left))
          (not (identical? (.-nested left) (.-nested right)))
          (= 42 (.-score (.-nested left)))))
   (identical? js/Object.prototype (js/Object.getPrototypeOf #js {:__proto__ 7}))
   (let [child #js {:__proto__ callback :add callback}]
     (and (identical? (js/Object.getPrototypeOf child) (.-add child))
          (= 42 (.add child 40))))
   (let [seen (atom [])]
     (try #js {:first (do (swap! seen conj :first) 1)
               :bad (do (swap! seen conj :bad) [])
               :later (swap! seen conj :later)}
          false
          (catch :default e (= [:first :bad] @seen))))
   (let [value #js {"\ud83d\ude00" \x :face (nth "😀" 0)}]
     (and (= "x" (aget value "😀")) (= "😀" (.-face value))))
   (try (js/String.fromCharCode 55296) false (catch js/TypeError e true))
   (= 42 (.callWithForty obj callback))
   (.callWithForty obj integer?)
   (let [id #uuid "ABCDEF01-2345-4678-9ABC-DEF012345678"
         text (.echo obj id)]
     (and (string? text) (= "abcdef01-2345-4678-9abc-def012345678" text)
          (= id (parse-uuid text))
          (= text (.callWithForty obj (fn [_] id)))))
   (uuid? (random-uuid))
   (let [instant #inst "1970-01-01T01:00:00.123+01:00"
         echoed (.echo obj instant)]
     (and (inst? echoed) (= instant echoed)
          (= 123 (inst-ms echoed) (.getTime instant) (.-epochMilliseconds instant))
          (.equals instant echoed)
          (= "1970-01-01T00:00:00.123Z" (.toString echoed))
          (= "UTC" (.-timeZoneId (.toZonedDateTimeISO instant "UTC")))))
   (let [before (js/Temporal.Instant.fromEpochNanoseconds -1N)
         next (.add before #js {:nanoseconds 1})
         after (.add next #js {:nanoseconds 1})
         echoed (.echo obj #inst "1969-12-31T23:59:59.999999999Z")]
     (and (= before echoed) (= -1 (inst-ms before) (.getTime before))
          (= -1N (.-epochNanoseconds echoed))
          (= 0 (inst-ms next) (inst-ms after))
          (neg? (compare next after))
          (= :ok (get {before :ok} echoed))
          (= 2 (count #{next after}))
          (= after (clojure.edn/read-string (pr-str after)))
          (= after (.shadowedInstant obj))
          (not (inst? (.toZonedDateTimeISO next "UTC")))
          (not (inst? (js/Object.create js/Temporal.Instant.prototype)))
          (not (inst? (.echo obj #js {:epochNanoseconds 1N})))))
   ;; A failed probe must retry on the same reference. A nested Clojure
   ;; exception must still unwind through the live getter and callback.
   (try (.probeInstant obj inst? (fn [] (throw (ex-info "probe exit" {})))) false
        (catch ExceptionInfo e (= "probe exit" (ex-message e))))
   (every? (fn [n]
             (let [x (js/Temporal.Instant.fromEpochNanoseconds n)
                   y (clojure.edn/read-string (pr-str x))]
               (and (inst? x) (= x y) (= n (.-epochNanoseconds y)))))
           [-8640000000000000000000N 8640000000000000000000N 1700000000123456789N])
   (let [n (.echo obj 7)]
     (and (= 7 n) (= :hit (get {7 :hit} n)) (contains? #{7} n)
          (not (= n 7.0)) (= 7.0 (double n)) (= 7/2 (/ n 2))))
   (= 7 (.echo obj 7.0))
   (= 0 (.echo obj 0))
   (= 9007199254740991 (.echo obj 9007199254740991))
   (= -9007199254740991 (.echo obj -9007199254740991))
   (= 9223372036854775808N (+' 9223372036854775807 (.echo obj 1)))
   (= 0.25 (.echo obj 0.25))
   (= 9007199254740992.0 (js/Number "9007199254740992"))
   (= -9007199254740992.0 (js/Number "-9007199254740992"))
   (js/Object.is (js/Number "-0") -0.0)
   (NaN? js/NaN)
   (infinite? js/Infinity)
   (= "bigint:7" (.inspectInteger obj (.echo obj 7N)))
   (= "bigint:9223372036854775807" (.inspectInteger obj 9223372036854775807))
   (= "bigint:-9223372036854775808" (.inspectInteger obj -9223372036854775808))
   (= "number:9007199254740991" (.inspectInteger obj 9007199254740991))
   (= "bigint:9007199254740992" (.inspectInteger obj 9007199254740992))
   (false? (.echo obj false))
   (nil? (.echo obj nil))
   (false? (undefined? (.echo obj nil)))
   (let [missing (.-missing data)]
     (and (nil? missing) (undefined? (.echo obj missing))
          (false? (boolean missing)) (= missing nil) (false? (identical? missing nil))
          (if missing false true)))
   (false? (nil? :js-undefined))
   (let [items (.-items data) alias (.-items data) other #js [2 3]
         local [2 3] lookup {items :hit}]
     (and (identical? items alias) (false? (identical? items other))
          (false? (identical? items local))
          (false? (identical? local items))
          (= items alias) (= [items] [alias]) (false? (= items other))
          (false? (= items local)) (false? (= local items))
          (= :hit (get lookup alias)) (= :miss (get lookup other :miss))))
   (let [token (js/Symbol "item") holder #js {:a token :b (js/Symbol "item")}
         held identical? seen (atom [])]
     (with-redefs [clojure.core/identical? (fn [x y] :changed)]
       (and (if (identical? (do (swap! seen conj :left) token)
                            (do (swap! seen conj :right) (.-a holder))) true false)
            (= [:left :right] @seen)
            (false? (identical? token (.-b holder)))
            (true? (held token (.-a holder)))
            (= :changed (apply identical? [token token]))
            (= :changed (#'clojure.core/identical? token (.-a holder))))))
   (let [linked (binding [*compiler-options* {:direct-linking true}]
                (eval '(fn [value] (aget value "items" 1))))]
     (with-redefs [clojure.core/aget (constantly :replacement)]
       (and (= :replacement (aget data "items" 1)) (== 3 (linked data)))))
   (try (.fail obj) false (catch :default e true))])
