(assert (= "record-item.cljc" *source-path*))
(swap! events conj [*file* (ns-name *ns*)])
