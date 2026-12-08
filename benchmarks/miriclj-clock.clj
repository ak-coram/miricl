;; Both guest drivers report elapsed nanoseconds on monotonic clocks.
(defn bench-clock [] (long (* 1000000.0 (.now js/performance))))
