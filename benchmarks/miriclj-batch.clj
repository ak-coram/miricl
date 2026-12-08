;; The last result of the batch escapes. For collection builders the complete
;; value reaches bench-check after the second clock read.
(defn bench-batch [n]
  (loop [remaining n last-result nil]
    (if (zero? remaining)
      last-result
      (recur (dec remaining) (bench-run)))))

(defn bench-sample [n]
  (let [start (bench-clock)
        result (bench-batch n)
        elapsed (- (bench-clock) start)]
    [elapsed (bench-check result)]))

;; A conservative effective resolution, including guest clock call overhead.
(defn bench-resolution []
  (loop [i 32 prev (bench-clock) best 1000000000]
    (if (zero? i)
      best
      (let [now (bench-clock)
            delta (- now prev)]
        (recur (dec i) now (if (and (pos? delta) (< delta best)) delta best))))))
