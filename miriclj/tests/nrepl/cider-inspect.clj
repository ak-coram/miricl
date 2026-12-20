;; nested
[[10 20] 42 nil "quote \" newline \n slash \\"]
;; saved
inspected-value
;; problem
(throw (ex-info "outer" {:answer 42} (ex-info "inner" {:cause 7})))
;; lazy
(range)
;; deferred
(def output-ready (promise))
(def output-future (future @output-ready (println "background Ω")
                          (binding [*out* *err*] (println "background error"))))
:started
;; release
(deliver output-ready :ready)
(deref output-future)
(println "foreground")
;; pretty
[10 20 30 [40]]
;; js-pretty
{:items #js [2 3]}
;; pretty-wrap
(let [v [:train {:stops #js ["Cegléd" "Szolnok"] :next [10 20 30]} :end]]
  (pprint v :width 24)
  v)
;; pretty-full-wrap
(let [v [[:long :enough :to :wrap] #js [1 2 3]]]
  (pprint v :full true :width 20)
  v)
;; pretty-lazy
(let [v (range)]
  (pprint v)
  v)
;; pretty-pending
[#js [1 2] (lazy-seq (throw (ex-info "forced" {})))]
;; pretty-tail
(cons 1 (lazy-seq (throw (ex-info "past the limit" {}))))
;; pretty-full
(range 52)
;; previous
(pp)
;; prefixed
(do (print "items ") (pprint [10 20] :width 10))
;; hook
(defn inspect-print [value writer options]
  (binding [*out* writer] (print (:label options) value)))
;; multiple
1 42

;; js-nested
(def inspected-roles #js ["first-child" nil js/undefined false 42N])
(def inspected-parent #js {:roles inspected-roles})
(def getter-reads (atom 0))
(js/Object.defineProperty inspected-parent "email"
  #js {:enumerable true :get (fn [] (swap! getter-reads inc))})
[inspected-parent]

;; js-replace
(set! (.-roles inspected-parent) #js ["new-child"])

;; js-change
(set! (.-roles inspected-parent) #js ["new-child" "after-pop"])

;; js-old
(identical? inspected-value inspected-roles)

;; js-listen
(def inspected-taps (atom []))
(def inspected-ready (promise))
(defn collect-inspected [x]
  (when (or (string? x) (false? x))
    (when (= 2 (count (swap! inspected-taps conj x)))
      (deliver inspected-ready @inspected-taps))))
(add-tap collect-inspected)

;; js-received
(try (deref inspected-ready 3000 :timeout)
     (finally (remove-tap collect-inspected)))

;; js-sparse
(let [items (js/Array. 3)]
  (aset items 1 js/undefined)
  (aset items 2 "last")
  items)

;; js-clear-history
nil nil nil

;; js-keys
(def inspection-symbol (js/Symbol "inspection-key"))
(def inspected-map (js/Map.))
(.set inspected-map inspected-parent 42)
(let [obj #js {}]
  (aset obj inspection-symbol inspected-map)
  obj)

;; js-key
(identical? inspected-value inspection-symbol)

;; js-map-key
(identical? inspected-value inspected-parent)

;; js-finish
(def inspected-value nil)
(def inspected-roles nil)
(def inspected-parent nil)
(def inspected-map nil)
(def inspection-symbol nil)
@getter-reads
