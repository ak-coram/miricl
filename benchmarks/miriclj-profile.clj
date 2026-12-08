;; The profiler selects the interval between these two host callbacks.
;; Validate the escaping result after closing the interval.
(defn bench-profile [iterations]
  (js/miricljBenchmarkMark)
  (let [result (bench-batch iterations)]
    (js/miricljBenchmarkMark)
    (bench-check result)))
