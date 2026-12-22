(ns goclj.sgf
  (:require [goclj.model :as m]
            [clojure.string :as text]))

(def file-limit 1048576)
(def axis "abcdefghijklmnopqrs")
(def axis-index (zipmap axis (range 19)))

(defn- fail [message] (throw (ex-info message {})))

(defn- skip-space [s i]
  (loop [j i]
    (let [c (get s j)]
      (if (and c (or (= c \space) (<= 9 (int c) 13)))
        (recur (inc j)) j))))

(defn- value-end [s start]
  ;; An ignored comment may contain escaped brackets, parens or semicolons.
  (loop [i start]
    (let [c (get s i)]
      (cond
        (nil? c) (fail (str "Unclosed SGF value at offset " start "."))
        (= c \]) i
        (= c \\) (recur (+ i 2))
        :else (recur (inc i))))))

(defn- read-values [s start]
  (loop [i start items []]
    (if (= (get s i) \[)
      (let [end (value-end s (inc i))]
        (when (>= (count items) 4096) (fail "Too many SGF values."))
        (recur (skip-space s (inc end)) (conj items (subs s (inc i) end))))
      (if (seq items) [items i] (fail (str "Missing SGF value at offset " i "."))))))

(defn- read-node [s offset]
  (loop [i (skip-space s (inc offset)) props {}]
    (let [end (loop [j i]
                (let [c (get s j)]
                  (if (and c (<= 65 (int c) 90)) (recur (inc j)) j)))]
      (if (= i end)
        [props i]
        (let [k (subs s i end)
              [items next-i] (read-values s (skip-space s end))]
          (when (contains? props k) (fail (str "Duplicate SGF property at " i ".")))
          (when (>= (count props) 256) (fail "Too many properties in one SGF node."))
          (recur next-i (assoc props k items)))))))

(defn- value [props k]
  (let [items (get props k)]
    (when (> (count items) 1) (fail (str "Expected a single " k " value.")))
    (first items)))

(defn- player-name [raw]
  ;; SGF SimpleText drops escaped line breaks and turns hard ones into
  ;; spaces. The scanner already checked for a dangling escape.
  (when raw
    (when (> (count raw) 8192) (fail "SGF player name too long."))
    (loop [i 0 out []]
      (if (< i (count raw))
        (let [escaped (= (nth raw i) \\)
              j (if escaped (inc i) i)
              c (nth raw j)]
          (if (or (= c \return) (= c \newline))
            (let [paired (= (get raw (inc j)) (if (= c \return) \newline \return))]
              (recur (+ j (if paired 2 1)) (if escaped out (conj out \space))))
            (recur (inc j) (conj out (if (<= 9 (int c) 13) \space c)))))
        (let [s (text/join out)] (when-not (text/blank? s) s))))))

(defn- komi [raw]
  ;; Keep the decimal spelling exactly. In particular zero is a value.
  (when (seq raw)
    (when-not (and (<= (count raw) 32) (re-matches #"[+-]?[0-9]+(\.[0-9]+)?" raw))
      (fail "Expected a decimal number for komi."))
    raw))

(defn- point [size v]
  ;; SGF starts at the top left and uses every letter, including i.
  (let [x (get axis-index (get v 0))
        y (get axis-index (get v 1))]
    (when-not (and (= (count v) 2) x y (< x size) (< y size))
      (fail (str "Invalid SGF point on the " size "×" size " board.")))
    (+ x (* size (- size 1 y)))))

(defn- setup-points [size v]
  (if (and (= (count v) 5) (= (nth v 2) \:))
    (let [a (point size (subs v 0 2))
          b (point size (subs v 3))
          x1 (mod a size) x2 (mod b size)
          y1 (quot a size) y2 (quot b size)]
      (when (or (> x1 x2) (< y1 y2)) (fail "Invalid SGF setup rectangle."))
      (for [y (range y2 (inc y1)) x (range x1 (inc x2))] (+ x (* y size))))
    [(point size v)]))

(defn- setup [board size props]
  (let [stones (for [[k color] [["AB" :black] ["AW" :white] ["AE" :empty]]
                     v (get props k) p (setup-points size v)]
                 [p color])]
    (mapv #(when-not (= % :empty) %)
          (reduce (fn [grid [p color]]
                    (when (nth grid p) (fail "Overlapping SGF setup stones."))
                    (assoc grid p color))
                  board stones))))

(defn- new-tree [props]
  (let [sz (or (value props "SZ") "19")
        size (some #(when (= sz (str %)) %) m/sizes)
        player (value props "PL")
        ha (value props "HA")
        handicap (when (and ha (<= 1 (count ha) 3) (every? #(<= 48 (int %) 57) ha))
                   (parse-long ha))]
    (when-not (= "1" (or (value props "GM") "1")) (fail "Expected a Go game."))
    (when-not size (fail "Choose a 9×9, 13×13 or 19×19 SGF file."))
    (when (and player (not (#{"B" "W"} player))) (fail "Expected PL[B] or PL[W]."))
    (when (and ha (nil? handicap)) (fail "Invalid handicap."))
    (let [turn (if (if player (= "W" player) (>= (or handicap 0) 2)) :white :black)]
      (-> (m/empty-tree size)
          (assoc :black-name (player-name (value props "PB"))
                 :white-name (player-name (value props "PW"))
                 :komi (komi (value props "KM")))
          (update-in [:nodes 0 :board] setup size props)
          (assoc-in [:nodes 0 :turn] turn)))))

(defn- replay [tree props]
  (let [black (value props "B")
        white (value props "W")
        move (or black white)
        {:keys [id turn depth]} (m/position tree)]
    (if-not move
      tree
      (do
        (when (and black white) (fail "Two moves in one SGF node."))
        (when (some props ["AB" "AW" "AE" "PL"])
          (fail "Setup and moves must be in separate SGF nodes."))
        (when-not (= turn (if black :black :white))
          (fail (str "Wrong player at move " (inc depth) ".")))
        (when (>= depth 512) (fail "SGF line exceeds 512 moves."))
        (let [size (:size tree)
              previous (get (:preferred tree) id)
              next-tree (if (or (= "" move) (= "tt" move))
                          (m/navigate tree :pass nil)
                          (let [candidate (m/placement tree (m/coordinate size (point size move)))]
                            (when (keyword? candidate)
                              (fail (str "Illegal move " (inc depth) " (" (name candidate) ").")))
                            (m/continue-with tree candidate)))]
          (when (= (count (:nodes tree)) (count (:nodes next-tree)))
            (fail (str "Duplicate SGF variation at move " (inc depth) ".")))
          ;; Ordinary SGF uses the first child as the main continuation.
          (if (and previous (not (value props "XP")))
            (assoc-in next-tree [:preferred id] previous)
            next-tree))))))

(def root-only #{"SZ" "GM" "FF" "CA" "AB" "AW" "AE" "PL" "HA" "PB" "PW" "KM"})
(def known (into root-only ["AP" "B" "W" "XC" "XP"]))

(defn- parse-sgf [s]
  (when-not (and (string? s) (<= (count s) file-limit))
    (fail "Expected at most 1 MiB of SGF text."))
  (let [start (skip-space s (if (= (get s 0) \ufeff) 1 0))]
    (when-not (= (get s start) \() (fail "Expected an SGF game starting with '('."))
    ;; Store fork points explicitly. Restoring one must not change redo.
    (loop [i (skip-space s (inc start)) tree nil stack [] expect :node
           n 0 selection nil omitted false]
      (let [c (get s i)]
        (cond
          (and (= c \;) (not= expect :sibling))
          (do
            (when (>= n 4096) (fail "SGF exceeds 4096 nodes."))
            (let [[props next-i] (read-node s i)
                  here (or tree (new-tree props))]
              (when (and tree (some root-only (keys props)))
                (fail "Game settings and setup are supported only in the first node."))
              (let [next-tree (replay here props)
                    marked (value props "XC")]
                (when (and marked selection) (fail "Multiple SGF cursor markers."))
                (recur next-i next-tree stack :any (inc n)
                       (if marked (:cursor next-tree) selection)
                       (or omitted (not (every? known (keys props))))))))
          (= expect :node) (fail (str "Expected an SGF node at offset " i "."))
          (= c \() (recur (skip-space s (inc i)) tree (conj stack (:cursor tree))
                          :node n selection omitted)
          (= c \))
          (if (seq stack)
            (recur (skip-space s (inc i)) (assoc tree :cursor (peek stack))
                   (pop stack) :sibling n selection omitted)
            (do
              (when-not (= (count s) (skip-space s (inc i)))
                (fail "Expected one SGF game per file."))
              (let [target (or selection (loop [id 0]
                                           (if-let [child (get (:preferred tree) id)]
                                             (recur child) id)))]
                [(m/select tree target) omitted])))
          :else (fail (str "Invalid SGF tree at offset " i ".")))))))

(defn import-sgf
  "Return the study with the matching board replaced and a flag for omitted annotations."
  [study s]
  (let [[tree omitted] (parse-sgf s)
        size (:size tree)]
    [(-> study (assoc :size size) (assoc-in [:studies size] tree)) omitted]))

(defn- sgf-point [size p]
  (if p
    (str "[" (nth axis (mod p size)) (nth axis (- size 1 (quot p size))) "]")
    "[]"))

(defn- write-setup [size board color key]
  (let [points (for [p (range (count board)) :when (= color (nth board p))]
                 (sgf-point size p))]
    (when (seq points) (str key (text/join points)))))

(defn- write-property [k v]
  (when v (str k "[" (text/escape v {\] "\\]" \\ "\\\\"}) "]")))

(defn- write-node [{:keys [size nodes preferred cursor black-name white-name komi]} id]
  (let [{:keys [turn board parent point]} (nth nodes id)]
    (str (if parent
           (str (if (= turn :white) ";B" ";W") (sgf-point size point)
                (when (and (= id (get preferred parent))
                           (not= id (first (:children (nth nodes parent)))))
                  "XP[]"))
           (str "(;FF[4]GM[1]CA[UTF-8]SZ[" size "]"
                (write-property "PB" black-name)
                (write-property "PW" white-name)
                (write-property "KM" komi)
                (write-setup size board :black "AB")
                (write-setup size board :white "AW")
                (when (= turn :white) "PL[W]")))
         (when (= id cursor) "XC[]"))))

(defn export-sgf
  "Write the whole tree in SGF order. Private properties remember the cursor and redo choices."
  [tree]
  (when (> (count (:nodes tree)) 4096) (fail "SGF exceeds 4096 nodes."))
  (loop [pending [0] out []]
    (if-let [item (peek pending)]
      (if (string? item)
        (recur (pop pending) (conj out item))
        (let [{:keys [children depth]} (nth (:nodes tree) item)]
          (when (> depth 512) (fail "SGF line exceeds 512 moves."))
          (recur (if (> (count children) 1)
                   (reduce (fn [stack child] (conj stack ")" child "("))
                           (pop pending) (rseq children))
                   (into (pop pending) children))
                 (conj out (write-node tree item)))))
      (text/join (conj out ")")))))
