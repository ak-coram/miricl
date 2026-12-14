(let [obj js/miricljInteropTest
      sum (.sum obj (js/miricljInteropTest.argument))
      url (js/URL. "https://example.test/?fruit=pear")
      data #js {:label "before" "items" #js [2 3]}
      callback (fn [n] (+ n 2))]
  [(== 42 sum)
   (= "pear" (.get (.-searchParams url) "fruit"))
   (= "after" (set! (.-label data) "after"))
   (= "after" (.-label data))
   (== 2 (.-length (.-items data)))
   (== 42 (.callWithForty obj callback))
   (= "bigint:9223372036854775807" (.inspectInteger obj 9223372036854775807))
   (= "bigint:-9223372036854775808" (.inspectInteger obj -9223372036854775808))
   (= "number:9007199254740991" (.inspectInteger obj 9007199254740991))
   (= "bigint:9007199254740992" (.inspectInteger obj 9007199254740992))
   (false? (.echo obj false))
   (nil? (.echo obj nil))
   (false? (undefined? (.echo obj nil)))
   (let [missing (.-missing data)]
     (and (nil? missing) (undefined? (.echo obj missing))
          (if missing false true)))
   (false? (nil? :js-undefined))
   (identical? (.-items data) (.-items data))
   (let [linked (binding [*compiler-options* {:direct-linking true}]
                (eval '(fn [value] (aget value "items" 1))))]
     (with-redefs [clojure.core/aget (constantly :replacement)]
       (and (= :replacement (aget data "items" 1)) (== 3 (linked data)))))
   (try (.fail obj) false (catch :default e true))])
