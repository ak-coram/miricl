;; JS test transport only. The model itself has no host dependencies.
(ns goclj.test
  (:require [goclj.model :as m] [goclj.sgf :as sgf] [clojure.string :as text]))

(def study (atom (m/new-study)))

(defn view [state problem]
  (let [tree (m/tree state)
        node (m/position tree)
        letters {:black "B" :white "W" nil "."}
        children #js []]
    (doseq [id (:children node)] (.push children id))
    #js {:size (:size tree) :id (:id node) :parent (:parent node)
         :blackName (:black-name tree) :whiteName (:white-name tree) :komi (:komi tree)
         :depth (:depth node) :move (:move node) :turn (letters (:turn node))
         :black (:black (:captures node)) :white (:white (:captures node))
         :review (m/review? node) :count (count (:nodes tree))
         :children children :board (text/join (map letters (:board node)))
         :error (if (keyword? problem) (name problem) problem)}))

(defn act! [action arg]
  (let [before @study]
    (case action
      "export" (sgf/export-sgf (m/tree before))
      "import" (try (view (reset! study (first (sgf/import-sgf before arg))) nil)
                    (catch ExceptionInfo e (view before (ex-message e))))
      (let [after (if (= action "reset") (m/new-study) (m/step before [(keyword action) arg]))
            problem (when (and (= action "play") (identical? before after))
                      (m/placement (m/tree before) arg))]
        (reset! study after)
        (view after problem)))))

(defn check-persistence! []
  (let [root (m/new-study)
        fork (reduce m/step root [[:play "B1"] [:play "A1"]])
        first-line (m/step fork [:play "A2"])
        second-line (-> first-line (m/step [:undo]) (m/step [:play "C3"]))
        promoted (m/step second-line [:promote])
        replay (-> second-line (m/step [:select 2]) (m/step [:play "A2"]))
        nodes (fn [s] (:nodes (m/tree s)))
        position (fn [s] (m/position (m/tree s)))]
    (assert (identical? fork (m/step fork [:play "A1"])))
    (assert (identical? replay (m/step replay [:select 3])))
    (assert (identical? root (m/step root [:promote])))
    (assert (identical? replay (m/step replay [:promote])))
    (assert (identical? promoted (m/step promoted [:promote])))
    (assert (= [] (:children (position fork))))
    (assert (= [3] (:children (nth (nodes first-line) 2))))
    (assert (= [3 4] (:children (nth (nodes second-line) 2))))
    (assert (= [4 3] (:children (nth (nodes promoted) 2))))
    (assert (= (position promoted) (position second-line)))
    (assert (= (nodes second-line) (nodes replay)))
    (assert (= 3 (:id (position replay))))
    (assert (= :white (first (:board (position fork)))))
    (assert (nil? (first (:board (position first-line)))))
    (assert (= :white (first (:board (position second-line)))))
    (assert (= 1 (count (nodes root))))
    (assert (= 4 (get (:preferred (m/tree second-line)) 2)))
    (assert (= 3 (get (:preferred (m/tree replay)) 2)))
    true))
