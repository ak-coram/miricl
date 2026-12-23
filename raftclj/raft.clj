(ns raftclj.raft)

;; Raft, Figure 2. A server sees only its own state, one message and the clock.
;; All indexes start at one. Entry zero matches every server's empty prefix.
(def ids ["A" "B" "C" "D" "E"])
(def seeds (zipmap ids (range 1 (inc (count ids)))))

(defn arm [s now]
  ;; Independent, repeatable pseudo-random election timers.
  (let [seed (mod (* 48271 (:seed s)) 2147483647)
        delay (if (= :leader (:role s)) 500 (+ 1600 (mod seed 1500)))]
    (assoc s :seed seed :since now :deadline (+ now delay))))

(defn server
  ([id now] (server ids id (get seeds id) now))
  ([members id seed now]
   (arm {:id id :members members :initial-seed seed :seed seed
         :role :follower :term 0 :vote nil :log [{:term 0}] :commit 0
         :pixels {} :votes #{} :match {} :next {}} now)))

(defn quorum-size [n] (inc (quot n 2)))
(defn quorum [members] (quorum-size (count members)))

(defn last-index [s] (dec (count (:log s))))
(defn last-term [s] (:term (peek (:log s))))
(defn rpc [s peer type body]
  (assoc body :type type :term (:term s) :from (:id s) :to peer))

(defn broadcast [s message]
  [s (mapv #(message s %) (remove #(= (:id s) %) (:members s)))])

(defn ask [s peer]
  (rpc s peer :request {:index (last-index s) :last-term (last-term s)}))

(defn append-rpc [s peer]
  (let [start (get (:next s) peer)
        entries (subvec (:log s) start)]
    (rpc s peer :append {:prev (dec start) :prev-term (:term (nth (:log s) (dec start)))
                         :entries entries :color (:color (peek entries)) :commit (:commit s)})))

(defn tally [candidate now]
  (let [members (:members candidate)]
    (if (< (count (:votes candidate)) (quorum members))
      [candidate []]
      (broadcast (arm (assoc candidate :role :leader
                             :next (zipmap members (repeat (count (:log candidate))))
                             :match (assoc (zipmap members (repeat 0))
                                           (:id candidate) (last-index candidate)))
                      now) append-rpc))))

(defn election [s now]
  (let [id (:id s)
        candidate (arm (assoc s :role :candidate :term (inc (:term s))
                              :vote id :votes #{id}) now)]
    (if (= 1 (count (:members s))) (tally candidate now) (broadcast candidate ask))))

(defn request [s {:keys [term from index last-term]} now]
  ;; The final term takes precedence over log length.
  (let [ours (:term (peek (:log s)))
        grant (and (= term (:term s)) (or (nil? (:vote s)) (= from (:vote s)))
                   (or (> last-term ours) (and (= last-term ours) (>= index (last-index s)))))
        voter (if grant (arm (assoc s :vote from) now) s)]
    [voter [(rpc voter from :vote {:ok grant})]]))

(defn vote [s {:keys [term from ok]} now]
  (if (and ok (= term (:term s)) (= :candidate (:role s)))
    (tally (update s :votes conj from) now)
    [s []]))

;; Apply the committed prefix in order. Application is synchronous here,
;; so lastApplied and commitIndex always move together.
(defn commit [s index]
  (loop [state s]
    (if (>= (:commit state) index)
      state
      (let [i (inc (:commit state))
            {:keys [cell color]} (nth (:log state) i)]
        (recur (assoc state :commit i :pixels (assoc (:pixels state) cell color)))))))

(defn reconcile [log start entries]
  ;; A delayed shorter RPC must leave a matching suffix intact.
  (loop [i start j 0]
    (cond
      (= j (count entries)) log
      (= i (count log)) (reduce conj log (subvec entries j))
      (= (:term (nth log i)) (:term (nth entries j))) (recur (inc i) (inc j))
      :else (reduce conj (subvec log 0 i) (subvec entries j)))))

(defn append-entries [s {:keys [term from prev prev-term entries] :as msg} now]
  (let [current (= term (:term s))
        follower (if current (arm (assoc s :role :follower :votes #{}) now) s)
        ok (and current (= prev-term (:term (get (:log s) prev))))
        index (+ prev (count entries))]
    [(if ok
       (commit (update follower :log reconcile (inc prev) entries) (min index (:commit msg)))
       follower)
     [(rpc s from :ack {:ok ok :prev prev :index index})]]))

(defn acknowledge [s {:keys [term from ok prev index]}]
  (let [matched (get (:match s) from)]
    (cond
      (or (not= :leader (:role s)) (not= term (:term s))) [s []]
      (and ok (> index matched))
      (let [leader (-> s (assoc-in [:match from] index) (assoc-in [:next from] (inc index)))]
        ;; Catching up to the committed prefix adds no votes for a later entry.
        (if (<= index (:commit s))
          [leader []]
          (let [members (:members leader)
                majority (nth (sort (vals (:match leader))) (- (count members) (quorum members)))]
            ;; Only a current-term entry can commit the preceding prefix by counting replicas.
            [(if (= term (:term (nth (:log s) majority))) (commit leader majority) leader) []])))

      ;; Retry only a rejection of the current probe, never an old failure.
      (and (not ok) (> prev matched) (= (inc prev) (get (:next s) from)))
      (let [retry (assoc-in s [:next from] prev)]
        [retry [(append-rpc retry from)]])
      :else [s []])))

(defn step [state msg now]
  ;; Any higher-term RPC (even a reply) forces a return to follower.
  (let [s (if (> (get msg :term 0) (:term state))
            (assoc state :term (:term msg) :role :follower :vote nil :votes #{} :match {} :next {})
            state)
        leader (= :leader (:role s))]
    (case (:type msg)
      :restart [(merge (server (:members s) (:id s) (:initial-seed s) now)
                       (select-keys s [:term :vote :log])) []]
      :timeout (if leader (broadcast (arm s now) append-rpc) (election s now))
      :request (request s msg now)
      :vote (vote s msg now)
      :append (append-entries s msg now)
      :ack (acknowledge s msg)
      :paint (if leader
               (let [entry (assoc (select-keys msg [:cell :color :at]) :term (:term s))
                     index (inc (last-index s))
                     next-s (-> s (update :log conj entry) (assoc-in [:match (:id s)] index))]
                 (if (= 1 (count (:members s)))
                   [(commit next-s index) []]
                   (broadcast next-s append-rpc)))
               [s []]))))
