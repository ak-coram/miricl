;; summaries
[(js/String. "private-box") (js/Symbol "private-symbol")
 (js/Error. "private-error") (.-graph js/miricljInteropTest)]

;; graph
(js-pprint (.-graph js/miricljInteropTest))

;; nested-graph
(pprint {:graph (.-graph js/miricljInteropTest)} :js true :width 32)

;; hidden
(js-pprint (.-graph js/miricljInteropTest) {:full true :hidden true})

;; numbers
(js-pprint #js [nil js/undefined true false 42N -0.0 js/NaN js/Infinity])

;; cut
(js-pprint "A😀B" :string-length 2)

;; short
(js-pprint (.-inventory js/miricljInteropTest))

;; expanded
(pprint (.-inventory js/miricljInteropTest) :js true)

;; full
(js-pprint (.-inventory js/miricljInteropTest) :full true)

;; expanded-full
(pprint (.-inventory js/miricljInteropTest) :full true)

;; entries
(js-pprint (.-inventory js/miricljInteropTest) :length 1 :full true)

;; depth
(js-pprint (.-inventory js/miricljInteropTest) :full true :level 1)

;; width
(js-pprint #js ["first" "second" "third"] :width 12)

;; debug
(defn ^:miriclj/debug inspect-js-local [obj]
  (throw (ex-info "Stopped to inspect a JS local" {})))
(inspect-js-local #js {:message "visible-on-demand"})

;; bare
obj

;; details
(js-pprint obj)

;; converted
(.-message obj)
