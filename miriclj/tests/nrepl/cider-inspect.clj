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
;; hook
(defn inspect-print [value writer options]
  (binding [*out* writer] (print (:label options) value)))
;; multiple
1 42
