(ns goclj.model
  (:require [clojure.zip :as zip]
            [clojure.data.zip :as dz]))

(def sizes [9 13 19])
(def columns "ABCDEFGHJKLMNOPQRST")
(def column-index (zipmap columns (range 19)))

;; The bottom row is first. A board is a persistent vector of nil, :black
;; and :white, so placing a stone shares all unchanged regions with its parent.
(defn coordinate [size point]
  (str (nth columns (mod point size)) (inc (quot point size))))

(defn point-at [size move]
  (when (and (string? move) (<= 2 (count move) 3))
    (let [column (get column-index (nth move 0))
          row (parse-long (subs move 1))]
      (when (and column (< column size) row (<= 1 row size))
        (let [point (+ column (* size (dec row)))]
          (when (= move (coordinate size point)) point))))))

(defn empty-tree [size]
  {:size size :cursor 0 :preferred {} :black-name nil :white-name nil :komi nil
   :nodes [{:id 0 :parent nil :depth 0 :move "Start" :point nil :children []
            :turn :black :captures {:black 0 :white 0} :passes 0
            :board (vec (repeat (* size size) nil))}]})

(defn new-study []
  {:size 9 :studies (zipmap sizes (map empty-tree sizes))})

(defn tree [study] (get (:studies study) (:size study)))
(defn position [tree] (nth (:nodes tree) (:cursor tree)))
(defn opponent [turn] (if (= turn :black) :white :black))
(defn review? [node] (>= (:passes node) 2))

(defn neighbors [size p]
  (let [x (mod p size)]
    (cond-> []
      (pos? x) (conj (dec p))
      (< (inc x) size) (conj (inc p))
      (>= p size) (conj (- p size))
      (< (+ p size) (* size size)) (conj (+ p size)))))

(defn surrounded [size board first-point]
  ;; Follow connected stones until a liberty proves the group is alive.
  ;; An explicit stack also handles a group covering the whole board.
  (let [color (nth board first-point)]
    (loop [stack [first-point] group #{}]
      (if-let [p (peek stack)]
        (if (contains? group p)
          (recur (pop stack) group)
          (let [adjacent (neighbors size p)]
            (when-not (some #(nil? (nth board %)) adjacent)
              (recur (reduce (fn [pending q]
                               (if (= color (nth board q)) (conj pending q) pending))
                             (pop stack) adjacent)
                     (conj group p)))))
        group))))

(defn capture [size board point enemy]
  (reduce (fn [[grid taken :as result] p]
            (if-let [group (and (= enemy (nth grid p)) (surrounded size grid p))]
              [(reduce #(assoc %1 %2 nil) grid group) (+ taken (count group))]
              result))
          [board 0] (neighbors size point)))

(defn placement [tree move]
  (let [size (:size tree)
        p (point-at size move)
        {:keys [board turn parent captures]} (position tree)]
    (cond
      (nil? p) :outside
      (nth board p) :occupied
      :else
      (let [[next-board taken] (capture size (assoc board p turn) p (opponent turn))]
        ;; Capture precedes suicide. Simple ko compares only with the
        ;; previous board on this branch, regardless of creation order.
        (cond
          (surrounded size next-board p) :suicide
          (and parent (= next-board (:board (nth (:nodes tree) parent)))) :ko
          :else {:move move :point p :board next-board :passes 0
                 :captures (update captures turn + taken)})))))

(defn select [tree id]
  (let [nodes (:nodes tree)]
    (if (and (integer? id) (<= 0 id) (< id (count nodes)) (not= id (:cursor tree)))
      (loop [child id preferred (:preferred tree)]
        (if-let [parent (:parent (nth nodes child))]
          (recur parent (assoc preferred parent child))
          (assoc tree :cursor id :preferred preferred)))
      tree)))

(defn continue-with [tree candidate]
  (let [here (position tree)
        nodes (:nodes tree)
        parent (:id here)]
    (if-let [child (some #(when (= (:move candidate) (:move (nth nodes %))) %)
                         (:children here))]
      (select tree child)
      (let [id (count nodes)
            node (assoc candidate :id id :parent parent :children []
                        :turn (opponent (:turn here)) :depth (inc (:depth here)))]
        (assoc tree :cursor id
               :preferred (assoc (:preferred tree) parent id)
               :nodes (conj (update-in nodes [parent :children] conj id) node))))))

(defn sibling [tree delta]
  (when-let [parent (:parent (position tree))]
    (let [children (:children (nth (:nodes tree) parent))]
      (loop [i 0]
        (if (= (:cursor tree) (nth children i))
          (get children (+ i delta))
          (recur (inc i)))))))

(defn active-path [{:keys [nodes cursor]}]
  (loop [path '() id cursor]
    (if id (recur (conj path id) (:parent (nth nodes id))) path)))

(defn variation? [nodes id]
  (when-let [parent (:parent (nth nodes id))]
    (not= id (first (:children (nth nodes parent))))))

(defn- cursor-location [{:keys [nodes] :as tree}]
  ;; Expose moves as zipper nodes, resolving child IDs only as we descend.
  ;; The constructor stores IDs again so positions keep their identity.
  (let [root (zip/zipper (comp seq :children)
                         #(map nodes (:children %))
                         (fn [node children] (assoc node :children (mapv :id children)))
                         (first nodes))]
    (reduce (fn [loc id]
              (some #(when (= id (:id (zip/node %))) %) (dz/children loc)))
            root (rest (active-path tree)))))

(defn promote
  "Make the path to the cursor the main line, preserving the order of other variations."
  [tree]
  (reduce (fn [tree loc]
            (if-let [before (zip/lefts loc)]
              (let [parent (zip/up loc)
                    children (cons (zip/node loc) (concat before (zip/rights loc)))
                    move (zip/make-node parent (zip/node parent) children)]
                (assoc-in tree [:nodes (:id move)] move))
              tree))
          tree (dz/ancestors (cursor-location tree))))

(defn navigate [tree action arg]
  (let [here (position tree)]
    (case action
      :play (let [candidate (placement tree arg)]
              (if (keyword? candidate) tree (continue-with tree candidate)))
      :pass (continue-with tree {:move "Pass" :point nil :board (:board here)
                                 :captures (:captures here) :passes (inc (:passes here))})
      :undo (select tree (:parent here))
      :redo (select tree (get (:preferred tree) (:id here)))
      :promote (promote tree)
      :select (select tree arg)
      :previous (select tree (sibling tree -1))
      :next (select tree (sibling tree 1))
      tree)))

(defn step
  "Pure study transition. An illegal play or unavailable action returns the original study."
  [study [action arg]]
  (if (= action :size)
    (if (and (contains? (:studies study) arg) (not= arg (:size study)))
      (assoc study :size arg) study)
    (let [before (tree study)
          after (navigate before action arg)]
      (if (identical? before after) study (assoc-in study [:studies (:size study)] after)))))
