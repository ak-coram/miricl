;; One sensor packet, two green threads. Both futures wait for the same delivery.
(let [batch (promise)
      coldest (future (apply min @batch))
      hottest (future (apply max @batch))
      packet (js/JSON.parse "{\"celsius\":[18,15,22,17,21]}")
      readings (.-celsius packet)]
  ;; Copy the host array to a persistent vector before sharing it with the workers.
  (deliver batch (mapv (fn [i] (long (aget readings i))) (range (.-length readings))))
  (let [low @coldest high @hottest]
    {:low low :high high :swing (- high low)}))
