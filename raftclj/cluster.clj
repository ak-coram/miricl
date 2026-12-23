(ns raftclj.cluster
  (:require [clojure.core.async :as a]
            [raftclj.raft :as raft]))

;; Only the display reads world. Each server owns its state and can
;; learn about its peers only through the messages in its inbox.
(defonce world (atom nil))
(defonce ticking (atom false))
(defonce commands (atom nil))

(defn run-server! [initial inbox replies]
  (a/go-loop [node initial]
    (let [[now msg] (a/<! inbox)
          [next-node rpcs] (if (= :reset (:type msg))
                             [(:initial msg) []]
                             (raft/step node msg now))]
      (a/>! replies [next-node rpcs])
      (recur next-node))))

(defn initial-world [members]
  {:now 0 :members members
   :nodes (zipmap members (map-indexed (fn [i id] (raft/server members id (inc i) 0)) members))
   :packets #queue [] :down #{} :isolated #{} :rpcs 0
   :painted 0 :committed 0 :pixels {} :latency 0})

;; The client's canvas survives a change of leader. Only a leader that
;; advances the committed prefix can acknowledge new pixels.
(defn observe [w {:keys [role id commit pixels log] :as node}]
  (cond-> (assoc-in w [:nodes id] node)
    (and (= role :leader) (> commit (:committed w)))
    (assoc :committed commit :pixels pixels
           :latency (- (:now w) (:at (nth log commit))))))

;; The client tries the newest leader. An isolated leader can still
;; accept paint until another one wins an election.
(defn leaders [{:keys [nodes down]}]
  (sort-by :term > (filter #(and (= :leader (:role %)) (not (down (:id %)))) (vals nodes))))

;; A fixed link delay means send order is also delivery order.
(defn transmit [{:keys [now isolated down] :as w} {:keys [from to] :as rpc}]
  (if (or (isolated from) (isolated to) (down to))
    w
    (update w :packets conj (assoc rpc :sent now :due (+ now 150)))))

;; The network waits for effects before advancing virtual time, so that
;; Step always observes a whole transition, including its outgoing RPCs.
(defn deliver [inboxes replies w msg]
  (let [id (:to msg)]
    (a/>! (get inboxes id) [(:now w) msg])
    (let [[node rpcs] (a/<! replies)]
      (reduce transmit (update (observe w node) :rpcs + (count rpcs)) rpcs))))

;; Paint the outline, then fill it. Repeat in a different color.
(def heart
  (let [rows ["..###..###.." ".#+++##+++#." "#++++++++++#" "#++++++++++#"
              ".#++++++++#." "..#++++++#.." "...#++++#..." "....#++#...." ".....##....."]]
    (vec (for [pass [\# \+] y (range (count rows)) x (range 12)
               :when (= pass (nth (nth rows y) x))]
           (+ 50 x (* y 16))))))

;; The simulated client issues writes on virtual deadlines, independent
;; of how many frames the browser needs to display the same interval.
(defn auto-paint [w period]
  (when-let [leader (and period (first (leaders w)))]
    (let [i (:painted w) cell (nth heart (mod i (count heart)))
          band (+ 5 (quot i (count heart)))
          due (or (:paint-due w) (+ (:now w) period))]
      {:type :paint :to (:id leader) :cell cell :color (inc (mod band 7))
       :due due :at due})))

;; Prefer an arriving packet over a simultaneous timeout. Break timer
;; ties in server order. A crashed server has no running timer.
(defn next-event [{:keys [now nodes down packets members]}]
  (let [packet (peek packets)]
    ;; No running timer precedes now. Drain simultaneous arrivals in FIFO order.
    (if (and packet (= now (:due packet)))
      packet
      (reduce (fn [event id]
                (let [deadline (:deadline (get nodes id))]
                  (if (and (not (down id)) (or (nil? event) (< deadline (:due event))))
                    {:type :timeout :to id :due deadline}
                    event)))
              packet members))))

(defn advance [inboxes replies w dt period]
  (let [until (+ (:now w) (or dt 0))]
    (loop [w w]
      (let [rpc (next-event w)
            paint (auto-paint w period)
            event (if (and paint (or (nil? rpc) (< (:due paint) (:due rpc)))) paint rpc)
            w (assoc w :paint-due (:due paint))]
        (if (and event (or (nil? dt) (<= (:due event) until)))
          (let [at (assoc w :now (:due event))
                ready (case (:type event)
                        :timeout at
                        :paint (-> at (update :painted inc) (dissoc :paint-due))
                        (update at :packets pop))
                after (deliver inboxes replies ready event)]
            (if dt (recur after) after))
          (assoc w :now until))))))

(defn toggle [w key id]
  (let [members (get w key)
        touches? (fn [rpc] (or (= id (:from rpc)) (= id (:to rpc))))]
    (if (members id)
      (update w key disj id)
      ;; Cut packets already in flight, even if the link heals quickly.
      (-> w (update key conj id)
          (update :packets #(into #queue [] (remove touches? %)))))))

(defn handle [inboxes replies w {:keys [type to dt] :as msg}]
  (case type
    :tick (advance inboxes replies w dt (:period msg))
    :step (advance inboxes replies w nil (:period msg))
    :reset (let [fresh (initial-world (:members w))]
             (doseq [[id initial] (:nodes fresh)]
               (deliver inboxes replies fresh {:type :reset :to id :initial initial}))
             fresh)
    :isolate (toggle w :isolated to)
    :crash (deliver inboxes replies (toggle w :down to) {:type :restart :to to})
    :barrier (do (a/put! (:reply msg) w) w)
    (if (or (nil? to) ((:down w) to)) w
        (deliver inboxes replies w (assoc msg :at (:now w))))))

;; Membership is fixed for the lifetime of the router and its server loops.
(defn start-cluster! [members]
  (when (and @commands (not= members (:members @world)))
    (throw (ex-info "Cannot resize a running cluster" {})))
  (when-not @commands
    (let [control (a/chan 8)
          inboxes (zipmap members (map (fn [_] (a/chan)) members))
          replies (a/chan)
          initial (initial-world members)]
      (when (or (empty? members) (not (every? identity members))
                (not= (count members) (count inboxes)))
        (throw (ex-info "Expected nonempty membership with distinct IDs excluding nil and false" {})))
      (reset! world initial)
      (reset! commands control)
      (doseq [[id inbox] inboxes]
        (run-server! (get (:nodes initial) id) inbox replies))
      (a/go-loop [w initial]
        (let [msg (a/<! control)
              after (handle inboxes replies w msg)]
          (reset! world after)
          (when (= :tick (:type msg)) (reset! ticking false))
          (recur after))))))

(defn start! [] (start-cluster! raft/ids))

;; Browser callbacks cannot park. Under load slow down the virtual clock
;; rather than queueing up animation frames behind user actions.
(defn send! [msg]
  (if (= :tick (:type msg))
    (when (compare-and-set! ticking false true) (a/put! @commands msg))
    (a/put! @commands msg)))
