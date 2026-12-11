(with-redefs [batch.defs/target (fn [x] [:live x])
              batch.calls/copied (fn [x] [:live-copy x])
              clojure.core/inc (fn [_] :live)]
  [(batch.calls/earlier 1) (batch.calls/later 2) (batch.calls/through-var 3)
   (batch.calls/open-call) (batch.calls/increment 4)
   (batch.linked/call-target 5) (batch.live/call-target 6) (batch.calls/call-copy 7)
   (clojure.core/batch-call 8)])
