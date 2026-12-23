(let [summary (clojure.test/run-tests 'batch.defs)]
  (assert (and (pos? (:pass summary)) (clojure.test/successful? summary))))
(assert (identical? (batch.calls/open-call) (keyword "replacement")))
(let [v batch.defs/held k (keyword "batch" "held")]
  (assert (identical? k (v 0)))
  (assert (identical? k (peek v)))
  (assert (= (range 1 32) (subvec (pop v) 1))))
(with-redefs [batch.defs/target (fn [x] [:live x])
              batch.calls/copied (fn [x] [:live-copy x])
              clojure.core/inc (fn [_] :live)]
  [(batch.calls/earlier 1) (batch.calls/later 2) (batch.calls/through-var 3)
   (batch.calls/open-call) (batch.calls/increment 4)
   (batch.linked/call-target 5) (batch.live/call-target 6) (batch.calls/call-copy 7)
   (clojure.core/batch-call 8)])
