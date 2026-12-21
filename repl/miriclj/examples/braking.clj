;; Expand the same stopping-distance calculation for each backend.
;; Use metres, seconds, and a positive constant deceleration.
(defmacro stopping-distance-fn []
  '(fn [run]
     (let [v (:speed run)
           reaction-distance (* v (:reaction run))
           braking-distance (/ (* v v) (* 2.0 (:deceleration run)))]
       (+ reaction-distance braking-distance))))

(def ^:miriclj/debug stopping-distance-hir (stopping-distance-fn))
(def ^{:miriclj/debug false :miriclj/native-disassembly true}
  stopping-distance-native (stopping-distance-fn))

(println "HIR")
(disassemble #'stopping-distance-hir)
(println "Native Wasm")
(disassemble #'stopping-distance-native)

;; At 20 m/s the train travels 25 m before braking and 40 m while braking.
(let [run {:speed 20 :reaction 1.25 :deceleration 5.0}]
  [(stopping-distance-hir run) (stopping-distance-native run)])
