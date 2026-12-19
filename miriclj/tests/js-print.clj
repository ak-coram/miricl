;; summaries
[(js/String. "private-box") (js/Symbol "private-symbol")
 (js/Error. "private-error") (.-graph js/miricljInteropTest)]

;; graph
(js-pp (.-graph js/miricljInteropTest))

;; hidden
(js-pretty-print (.-graph js/miricljInteropTest) {:full true :hidden true})

;; numbers
(js-pp #js [nil js/undefined true false 42N -0.0 js/NaN js/Infinity])

;; cut
(js-pp "A😀B" :string-length 2)

;; short
(js-pp (.-inventory js/miricljInteropTest))

;; full
(js-pp (.-inventory js/miricljInteropTest) :full true)

;; entries
(js-pp (.-inventory js/miricljInteropTest) :length 1 :full true)

;; depth
(js-pp (.-inventory js/miricljInteropTest) :full true :level 1)

;; width
(js-pp #js ["first" "second" "third"] :width 12)

;; debug
(defn ^:miriclj/debug inspect-js-local [obj]
  (throw (ex-info "Stopped to inspect a JS local" {})))
(inspect-js-local #js {:message "visible-on-demand"})

;; bare
obj

;; details
(js-pp obj)

;; converted
(.-message obj)
