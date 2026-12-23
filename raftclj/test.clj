(ns raftclj.test
  (:require [raftclj.raft :as r]
            [raftclj.cluster :as c]
            [clojure.core.async :as a]
            [clojure.test :refer [deftest is run-tests successful?]]))

;; Deliver one RPC at a time, retaining packets for delayed or duplicate delivery.
(def timeout {:type :timeout})
(def paint {:type :paint :cell 12 :color 3 :at 100})
(defn fresh [id] (r/server id 0))
(defn receive [s msg] (first (r/step s msg 100)))
(defn packet [s msg id]
  (first (filter #(= id (:to %)) (second (r/step s msg 100)))))
(defn elect [s]
  (let [candidate (receive s timeout)
        ballot (fn [id] (packet (fresh id) (packet s timeout id) (:id s)))]
    (reduce receive candidate [(ballot "B") (ballot "C")])))

(deftest elections
  (let [a (fresh "A") b (fresh "B") request (packet a timeout "B")
        vote (packet b request "A")
        candidate (receive (receive a timeout) vote)
        restarted (receive (receive b request) {:type :restart})]
    (is (= :candidate (:role (receive candidate vote))))
    (is (= :leader (:role (elect a))))
    (is (false? (:ok (packet restarted (packet (fresh "C") timeout "B") "C"))))
    (is (= :follower (:role (receive (elect a) (assoc vote :term 2)))))))

(deftest singleton
  (let [leader (receive (r/server [0] 0 1 0) timeout)
        [written rpcs] (r/step leader paint 100)]
    (is (= :leader (:role leader)))
    (is (empty? rpcs))
    (is (= 1 (:commit written)))
    (is (= {12 3} (:pixels written)))))

(deftest even-majority
  (let [nodes (:nodes (c/initial-world [0 1 2 3]))
        initial (receive (get nodes 0) {:type :restart})
        ballot (fn [id] (packet (get nodes id) (packet initial timeout id) 0))
        tied (-> initial (receive timeout) (receive (ballot 1)) (receive (ballot 1)))
        leader (receive tied (ballot 2))
        ack (fn [id] (packet (get nodes id) (packet leader paint id) 0))
        waiting (-> leader (receive paint) (receive (ack 1)) (receive (ack 1)))]
    (is (= :candidate (:role tied)))
    (is (= :leader (:role leader)))
    (is (= 0 (:commit waiting)))
    (let [committed (receive waiting (ack 2))
          caught-up (receive committed (ack 3))]
      (is (= {12 3} (:pixels committed)))
      (is (= 1 (:commit caught-up)))
      (is (= 1 (get-in caught-up [:match 3])))
      (is (= 1 (:prev (packet caught-up timeout 3)))))))

(deftest replication
  (let [a (elect (fresh "A")) b (fresh "B")
        append (packet a paint "B")
        ack (packet b append "A")
        waiting (receive (receive a paint) ack)
        leader (receive waiting (packet (fresh "C") (packet a paint "C") "A"))
        follower (receive b append)
        heartbeat (packet leader timeout "B")]
    (is (= 0 (:commit (receive waiting ack))))
    (is (= {} (:pixels follower)))
    (is (= {12 3} (:pixels leader)))
    (is (= {12 3} (:pixels (receive follower heartbeat))))
    (is (false? (:ok (packet follower (packet (fresh "D") timeout "B") "D"))))
    (is (false? (:ok (packet b heartbeat "A"))))
    (is (= (:log follower) (:log (receive follower {:type :restart}))))))

(deftest repair
  ;; A restarts with a surviving old-term entry. B missed the entry, and
  ;; C has a conflicting suffix. Replicating the old entry cannot commit it.
  (let [old (receive (elect (assoc (fresh "A") :term 1)) paint)
        a (elect (receive old {:type :restart}))
        probe (packet a timeout "B")
        retry (packet a (packet (fresh "B") probe "A") "B")
        b (receive (fresh "B") retry)
        c (assoc (fresh "C") :term 1 :log [{:term 0} {:term 1 :cell 1 :color 1}])
        leader (-> a (receive (packet (fresh "B") retry "A"))
                   (receive (packet c (assoc retry :to "C") "A")))
        newer (receive b (packet leader (assoc paint :cell 15) "B"))]
    (is (= (:log a) (:log b)))
    (is (= (:log a) (:log (receive c (assoc retry :to "C")))))
    (is (= 0 (:commit leader)))
    (is (= 3 (count (:log (receive newer retry)))))))

;; Wait for the network to process a sequence of controls, without sleeps.
(defn simulate! [& controls]
  (let [reply (a/chan 1)]
    (doseq [msg controls] (c/send! msg))
    (c/send! {:type :barrier :reply reply})
    (a/<!! reply)))

(deftest simultaneous-arrivals
  (c/start!)
  ;; Elect at 300 and send appends at 650 to tie the leader's heartbeat at 800.
  (let [step {:type :step}
        first-arrival (simulate! {:type :reset} (assoc timeout :to "A")
                                 {:type :tick :dt 650} (assoc paint :to "A") step)
        second-arrival (simulate! step)]
    (is (= 800 (:now first-arrival) (:now second-arrival)))
    (is (= 1 (r/last-index (get-in first-arrival [:nodes "B"]))))
    (is (= 0 (r/last-index (get-in first-arrival [:nodes "C"]))))
    (is (= 1 (r/last-index (get-in second-arrival [:nodes "C"]))))
    (is (= 800 (get-in second-arrival [:nodes "A" :deadline])))
    (let [drained (simulate! {:type :tick :dt 0})]
      (is (every? #(= 1 (r/last-index %)) (vals (:nodes drained))))
      (is (> (get-in drained [:nodes "A" :deadline]) (:now drained))))))

(deftest partition-and-recovery
  (c/start!)
  (let [elect-for {:type :tick :dt 400}
        settle {:type :tick :dt 1000}
        isolate {:type :isolate :to "A"}
        crash {:type :crash :to "E"}
        draw (assoc paint :to "A")]
    (simulate! {:type :reset} (assoc timeout :to "A") elect-for)
    (is (= {12 3} (:pixels (simulate! draw settle))))
    ;; A accepts another write while B wins the votes of C and D.
    (let [split (simulate! isolate crash (assoc draw :color 4) (assoc timeout :to "B") elect-for)]
      (is (= :leader (get-in split [:nodes "A" :role])))
      (is (= :leader (get-in split [:nodes "B" :role])))
      (is (= 4 (get-in split [:nodes "A" :log 2 :color])))
      (is (= 1 (:committed split))))
    (is (= 2 (:committed (simulate! (assoc draw :to "B" :color 5) settle))))
    (let [healed (simulate! isolate crash settle)]
      (is (= :follower (get-in healed [:nodes "A" :role])))
      (is (= {12 5} (:pixels healed)))
      (is (every? #(= {12 5} (:pixels %)) (vals (:nodes healed)))))))

(deftest frame-independent-paint
  (c/start!)
  (let [start [{:type :reset} (assoc timeout :to "A")]
        tick {:type :tick :dt 2000 :period 100}
        big (apply simulate! (conj start tick))
        small (do (apply simulate! start)
                  (dotimes [_ 19] (simulate! (assoc tick :dt 100)))
                  (simulate! (assoc tick :dt 100)))]
    (is (= 14 (:committed big)))
    (is (= big small))))

(when-not (successful? (run-tests)) (miriclj/exit 1))
