(ns raftclj.view
  (:require ["pixi.js" :as pixi]))

(def palette ["#ffffea" "#222222" "#0055aa" "#66bbbb"
              "#559944" "#ffcc44" "#ee7744" "#bb5577"])

;; The simulation owns time. Pixi only draws when the page presents a frame.
(defonce scene (volatile! nil))

(defn ^:async init! [element]
  (let [app (new pixi/Application)]
    (await (.init app #js {:autoStart false :backgroundAlpha 0 :antialias true}))
    (when-let [old @scene]
      (.destroy (:app old) true #js {:children true}))
    (.appendChild element (.-canvas app))
    (vreset! scene {:app app :element element
                    :wires (.addChild (.-stage app) (new pixi/Graphics))
                    :packets (.addChild (.-stage app) (new pixi/Graphics))})
    nil))

;; Two cards on the left and three on the right. Nest three routes above
;; the editor from A and three below from B, leaving every pixel visible.
(defn port [box id]
  (let [r (.getBoundingClientRect (.getElementById js/document (str "node-" id)))]
    [(- (if (#{"A" "B"} id) (.-right r) (.-left r)) (.-left box))
     (+ (- (.-top r) (.-top box)) (* 0.5 (.-height r)))]))

(defn route [[x y] [u v] a b height]
  (if (= x u)
    (let [long? (= [a b] ["C" "E"])
          rail (+ x (cond (= a "A") 7 long? -14 :else -7))
          start (if long? y (+ y 10)) end (if long? v (- v 10))]
      [[x start] [rail start] [rail end] [u end]])
    (let [top (= a "A")
          lane (if top ({"C" 2 "D" 1 "E" 0} b) ({"C" 0 "D" 1 "E" 2} b))
          sign (if top -1 1)
          left (+ x 14 (* 8 lane)) right (- u 20 (* 6 lane))
          edge (+ 7 (* 7 lane)) rail (if top edge (- height edge))
          start (+ y (* sign 12 (- 2 lane))) end (+ v (* sign 24))]
      [[x start] [left start] [left rail] [right rail] [right end] [u end]])))

;; Each straight segment maps distance along the wire to a position.
;; Calculate the bends and slopes once per layout, in both directions.
(defn motion [points]
  (let [[length locate]
        (reduce (fn [[start previous] [[x y] [u v]]]
                  (let [dx (- u x) dy (- v y) d (+ (abs dx) (abs dy))]
                    (if (zero? d)
                      [start previous]
                      (let [sx (/ (double dx) d) sy (/ (double dy) d)]
                        [(+ start d)
                         (fn [at]
                           (if (< at start)
                             (previous at)
                             (let [along (- at start)]
                               [(+ x (* sx along)) (+ y (* sy along))])))]))))
                [0 (constantly (first points))] (partition 2 1 points))]
    (fn [fraction] (locate (* length fraction)))))

(defn layout! [{:keys [element app wires]} width height down isolated]
  (.resize (.-renderer app) width height)
  (.clear wires)
  (let [box (.getBoundingClientRect element)
        ids (remove #(or (down %) (isolated %)) ["A" "B" "C" "D" "E"])
        ports (into {} (map (fn [id] [id (port box id)]) ids))]
    (reduce
      (fn [routes [a b]]
        (let [points (route (ports a) (ports b) a b height)
              [x y] (first points)]
          (.moveTo wires x y)
          (doseq [[u v] (rest points)] (.lineTo wires u v))
          (.stroke wires #js {:width 1.5 :color "#999988"})
          (assoc routes [a b] (motion points) [b a] (motion (reverse points)))))
      {} (for [a ids b ids :when (neg? (compare a b))] [a b]))))

(defn square! [g x y r color]
  (.fill (.rect g (- x r) (- y r) (* 2 r) (* 2 r)) color))

(defn packet! [g [x y] {:keys [type color ok]}]
  (let [reply (if ok "#559944" "#ee7744")]
    (case type
      :append (do (square! g x y (if color 6 4) (if color "#222222" "#0055aa"))
                  (square! g x y (if color 4 2) (nth palette (or color 0))))
      :ack (square! g x y 3 reply)
      (:request :vote)
      (-> g (.moveTo x (- y 7)) (.lineTo (+ x 7) y) (.lineTo x (+ y 7))
          (.lineTo (- x 7) y) (.closePath)
          (.fill (if (= type :request) "#ffcc44" reply)) (.stroke "#222222")))))

(defn draw! [{:keys [now down isolated packets]} offset]
  (when-let [{:keys [element app routes layout] :as s} @scene]
    (let [width (.-clientWidth element) height (.-clientHeight element)
          key [width height down isolated]
          paths (if (= key layout) routes (layout! s width height down isolated))
          g (:packets s)]
      (when-not (= key layout)
        (vreset! scene (assoc s :layout key :routes paths)))
      (.clear g)
      (doseq [{:keys [sent due from to] :as packet} packets]
        (when-let [path (paths [from to])]
          (packet! g (path (min 1.0 (/ (double (+ (- now sent) offset)) (- due sent)))) packet)))
      (.render app))))
