(ns raftclj.app
  (:require [raftclj.raft :as raft]
            [raftclj.cluster :as c]
            [raftclj.view :as view]))

(defonce selected (atom "A"))
(defonce brush (atom 2))
(defonce paused (atom false))
(defonce automatic (atom false))
(defonce sample (volatile! nil))
(defonce cursor (atom nil))

(defn el [id] (.getElementById js/document id))
(defn find-in [node selector] (.querySelector node selector))
(defn text! [node s]
  (when (not= s (.-textContent node)) (set! (.-textContent node) s)))
(defn on! [node event f] (.addEventListener node event f))
(defn click! [id f] (on! (el id) "click" (fn [_] (f) nil)))
(defn pressed! [node value] (.toggle (.-classList node) "selected" value))
(defn number-in [id] (js/Number (.-value (el id))))

(defn paint! [cell color]
  (when-let [leader (first (c/leaders @c/world))]
    (c/send! {:type :paint :to (:id leader) :cell cell :color color})))

(defn tile! [ctx cell color size inset]
  (set! (.-fillStyle ctx) color)
  (let [edge (- size (* 2 inset))]
    (.fillRect ctx (+ (* size (mod cell 16)) inset)
                   (+ (* size (quot cell 16)) inset) edge edge)))

(defn pixels! [canvas pixels size]
  (let [ctx (.getContext canvas "2d")]
    (set! (.-fillStyle ctx) (first view/palette))
    (.fillRect ctx 0 0 (* 16 size) (* 16 size))
    (reduce-kv (fn [_ cell color] (tile! ctx cell (nth view/palette color) size 0))
               nil pixels)
    ctx))

(defn replica! [canvas {:keys [pixels log commit]} old]
  ;; A committed prefix cannot change. Check the last applied entry's
  ;; identity too, since Reset can replace the entire cluster between frames.
  (let [start (:commit old)]
    (if (and start (pos? start) (<= start commit)
             (identical? (nth log start) (nth (:log old) start)))
      (let [ctx (.getContext canvas "2d")]
        (doseq [{:keys [cell color]} (subvec log (inc start) (inc commit))]
          (tile! ctx cell (nth view/palette color) 4 0)))
      (pixels! canvas pixels 4))))

(defn board! [pixels leader committed]
  (let [ctx (pixels! (el "board") pixels 20)
        pending (when leader
                  (let [log (:log leader)]
                    (subvec log (min (count log) (inc committed)))))]
    ;; A small inset square previews a write awaiting acknowledgement.
    (doseq [{:keys [cell color]} pending]
      (tile! ctx cell "#555588" 20 3)
      (tile! ctx cell (nth view/palette color) 20 4))
    (set! (.-fillStyle ctx) "#55555535")
    (dotimes [n 16]
      (.fillRect ctx (* 20 n) 0 1 320)
      (.fillRect ctx 0 (* 20 n) 320 1))
    (when-let [cell @cursor]
      (set! (.-strokeStyle ctx) "#bb5577")
      (set! (.-lineWidth ctx) 2)
      (.strokeRect ctx (inc (* 20 (mod cell 16))) (inc (* 20 (quot cell 16))) 18 18))
    (text! (el "client") (if leader (str "Via " (:id leader) " · " (count pending) " pending")
                             "Waiting for a leader"))))

(def log-width 16)
(defn log-start [log] (max 1 (- (count log) log-width)))

(defn log-tile! [tile i entry applied?]
  (let [style (.-style tile)
        color (when entry (nth view/palette (:color entry)))]
    (set! (.-title tile) (if entry (str "#" i " · term " (:term entry)
                                         (if applied? " · applied" " · pending")) ""))
    (set! (.-borderColor style) (if entry (if applied? "#555" color) ""))
    (set! (.-background style) (if (and entry applied?) color ""))))

(defn log! [card {:keys [log commit]} old]
  (let [row (find-in card ".log") tiles (.-children row)
        old-log (:log old) old-commit (:commit old)
        start (log-start log)
        shift (- start (log-start old-log))
        retained (if (and old (<= 0 shift)) (max 0 (- log-width shift)) 0)]
    ;; Recycle tiles that slid out of view. The retained tiles still have
    ;; the same indices, but reconciliation may have replaced their entries.
    (when (pos? retained)
      (dotimes [_ shift] (.appendChild row (.-firstElementChild row))))
    (dotimes [n log-width]
      (let [i (+ start n) entry (get log i) applied? (<= i commit)]
        (when-not (and (< n retained) (identical? entry (get old-log i))
                       (= applied? (<= i old-commit)))
          (log-tile! (.item tiles n) i entry applied?))))))

(defn node! [{:keys [now isolated down nodes]} id old]
  (let [{:keys [role term vote votes since deadline pixels commit] :as s} (nodes id)
        card (el (str "node-" id))
        mode (cond (down id) :down (isolated id) :isolated :else role)
        label (cond (down id) "offline" (isolated id) (str (name role) " · cut") :else (name role))]
    (pressed! card (= id @selected))
    (.setAttribute card "data-role" (name mode))
    (text! (find-in card "strong") (str id " · " label))
    (text! (find-in card ".replica span")
           (str "Term " term "\n" (if (= role :candidate) (str "Votes " (count votes) "/3")
                                    (str "Vote " (or vote "–")))
                "\nApplied " commit))
    (set! (.-width (.-style (find-in card ".timer i")))
          (str (if (down id) 0 (quot (* 100 (- deadline now)) (- deadline since))) "%"))
    (when-not (identical? pixels (:pixels old))
      (replica! (find-in card "canvas") s old))
    (when (or (not= commit (:commit old)) (not (identical? (:log s) (:log old))))
      (log! card s old))))

(defn status! [{:keys [nodes down isolated committed now]} ls]
  (let [id @selected s (nodes id)
        online (- 5 (count down))
        connected (count (remove #(or (down %) (isolated %)) raft/ids))
        health (cond (< connected 3) "No quorum" (seq isolated) "Partitioned"
                     (empty? ls) "Electing" (> (count ls) 1) "Converging" (seq down) "Degraded" :else "Healthy")]
    (text! (el "status")
           (str health (if (> (count ls) 1) "   Leaders " "   Leader ") (if (seq ls) (apply str (map #(str (:id %) "/T" (:term %) " ") ls)) "– ")
                "  Online " online "/5   Connected " connected "/5   Majority 3   Committed " committed))
    (text! (el "selected") (str "Server " id))
    (text! (el "crash") (if (down id) "Restart" "Crash"))
    (text! (el "isolate") (if (isolated id) "Reconnect" "Isolate"))
    (text! (el "timeout") (if (= :leader (:role s)) "Heartbeat" "Timeout"))
    (set! (.-disabled (el "timeout")) (boolean (down id)))
    (when-not (.-hidden (el "details"))
      (text! (el "details")
             (str "Log " (raft/last-index s) "   Commit " (:commit s)
                  "   Applied " (:commit s) "   "
                  (if (down id) "Stopped" (str "Timer " (- (:deadline s) now) " ms"))
                  (when (= :leader (:role s))
                    (str "\nPeer match/next   "
                         (apply str (for [peer raft/ids :when (not= id peer)]
                                      (str peer " " (get (:match s) peer) "/" (get (:next s) peer) "   "))))))))))

(defonce previous (volatile! nil))
(defn render! [world]
  (let [ls (c/leaders world) leader (first ls)
        key [(:committed world) (:pixels world) (:id leader) (:log leader) (:commit leader) @cursor]]
    (doseq [id raft/ids] (node! world id (get-in @previous [:nodes id])))
    (when (not= key (:board @previous)) (board! (:pixels world) leader (:committed world)))
    (status! world ls)
    (vreset! previous {:world world :nodes (:nodes world) :board key})))

(defn choose! [i]
  (reset! brush i)
  (dotimes [j 8] (pressed! (el (str "color-" j)) (= j i))))

(defn drawing! []
  (doseq [[i label] (map-indexed vector ["Erase" "Ink" "Blue" "Teal" "Green" "Gold" "Coral" "Rose"])]
    (let [button (.createElement js/document "button")]
      (set! (.-id button) (str "color-" i))
      (set! (.-title button) label)
      (set! (.-background (.-style button)) (nth view/palette i))
      (.appendChild (el "palette") button)
      (click! (.-id button) #(choose! i))))
  (choose! @brush)
  (let [board (el "board") last-cell (volatile! nil)
        draw (fn [e]
               (let [x (js/Math.floor (/ (double (.-offsetX e)) 20))
                     y (js/Math.floor (/ (double (.-offsetY e)) 20))
                     cell (+ x (* 16 y))]
                 (when (and (= 1 (.-buttons e)) (<= 0 x 15) (<= 0 y 15) (not= cell @last-cell))
                   (vreset! last-cell cell)
                   (paint! cell @brush)))
               nil)]
    (on! board "pointerdown" (fn [e] (vreset! last-cell nil) (reset! cursor nil) (draw e)))
    (on! board "pointermove" draw)
    (on! board "blur" (fn [_] (reset! cursor nil)))
    (on! board "keydown"
         (fn [e]
           (let [k (.-key e) cell (or @cursor 0)
                 delta (get {"ArrowUp" -16 "ArrowDown" 16 "ArrowLeft" -1 "ArrowRight" 1} k)]
             (when (or delta (= k " "))
               (.preventDefault e)
               (reset! cursor (mod (+ cell (or delta 0)) 256))
               (when-not delta (paint! cell @brush))))
           nil))))

(defn pause! [value]
  (reset! paused value)
  (text! (el "pause") (if value "Resume" "Pause")))

(defn paint-period [] (when @automatic (quot 1000 (number-in "rate"))))

(defn controls! []
  (doseq [id raft/ids]
    (let [card (.cloneNode (.-firstElementChild (.-content (el "node"))) true)]
      (set! (.-id card) (str "node-" id))
      (dotimes [_ log-width] (.appendChild (find-in card ".log") (.createElement js/document "i")))
      (.appendChild (el (if (#{"A" "B"} id) "left" "right")) card)
      (click! (.-id card) #(reset! selected id))))
  (doseq [op [:crash :isolate :timeout]]
    (click! (name op) #(c/send! {:type op :to @selected})))
  (click! "inspect" #(let [details (el "details")]
                       (set! (.-hidden details) (not (.-hidden details)))))
  (click! "pause" #(pause! (not @paused)))
  (click! "step" #(do (pause! true) (c/send! {:type :step :period (paint-period)})))
  (click! "auto" #(pressed! (el "auto") (swap! automatic not)))
  (click! "reset" #(do (pause! false) (vreset! sample nil) (c/send! {:type :reset}))))

(defn metrics! [time {:keys [rpcs committed packets latency now]} rendered?]
  (let [[start frames sent writes then] (or @sample [time 0 rpcs committed now])
        drawn (if rendered? (inc frames) frames)
        elapsed (- time start)
        rate (fn [n] (js/Math.round (/ (* 1000.0 n) elapsed)))]
    (cond
      (< now then) (vreset! sample nil)
      (>= elapsed 1000)
      (do (vreset! sample [time 0 rpcs committed now])
          (text! (el "metrics")
                 (str (rate drawn) " fps   " (rate (- now then)) " sim ms/s   " (max 0 (rate (- rpcs sent))) " RPC/s   "
                      (max 0 (rate (- committed writes))) " commits/s   "
                      latency " ms commit (sim)   " (count packets) " in flight   6 go loops")))
      :else (vreset! sample [start drawn sent writes then]))))

(defonce tick (volatile! nil))
(defn frame! [time]
  (let [world @c/world
        [start step] (or @tick [time 0])
        elapsed (- time start)
        busy @c/ticking
        speed (number-in "speed")
        ;; Animate within the outstanding tick. The router alone can
        ;; deliver a packet, even if its display has reached the endpoint.
        offset (if busy (* speed elapsed) 0)
        changed? (or @paused (not (identical? world (:world @previous))))
        draw? (or changed? (and busy (< offset step) (seq (:packets world))))]
    (when-not busy
      (let [dt (js/Math.round (* speed (min elapsed 100)))]
        (vreset! tick [time dt])
        (when-not @paused
          (c/send! {:type :tick :dt dt :period (paint-period)}))))
    (when changed? (render! world))
    (when draw? (view/draw! world (min offset step)))
    (metrics! time world draw?)
    (js/requestAnimationFrame frame!)
    nil))

(defn ^:async mount! []
  (controls!)
  (drawing!)
  (c/start!)
  (await (view/init! (el "wires")))
  (js/requestAnimationFrame frame!)
  nil)
