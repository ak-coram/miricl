(ns clojure.zip
  (:refer-clojure :exclude [next replace remove]))

;; A location pairs a node with its route back to the root. Keep the
;; operations in metadata so callers can add their own traversal markers.
(defn zipper
  "Create a location at root. branch? tests a node, children returns its
   child sequence, and make-node takes a node and its new children."
  [branch? children make-node root]
  (with-meta [root nil]
    {:zip/branch? branch? :zip/children children :zip/make-node make-node}))

(defn seq-zip
  "Create a zipper for a tree whose branches are sequences."
  [root]
  (zipper seq? identity
          (fn [n kids] (with-meta (or kids '()) (meta n)))
          root))

(defn vector-zip
  "Create a zipper for a tree whose branches are vectors."
  [root]
  (zipper vector? seq
          (fn [n kids] (with-meta (vec kids) (meta n)))
          root))

(defn xml-zip
  "Create a zipper for XML elements with :content children and text leaves."
  [root]
  (zipper (complement string?) (comp seq :content)
          (fn [n kids] (assoc n :content (when kids (vec kids))))
          root))

(defn- location [loc value frame]
  (with-meta [value frame] (meta loc)))

(defn node
  "Return the node at loc."
  [loc]
  (first loc))

(defn branch?
  "Test whether the current node can have children, even if empty."
  [loc]
  ((:zip/branch? (meta loc)) (node loc)))

(defn children
  "Return a branch's children. Throws on a leaf."
  [loc]
  (if (branch? loc)
    ((:zip/children (meta loc)) (node loc))
    (throw (ex-info "Called children on a leaf node" {:node (node loc)}))))

(defn make-node
  "Rebuild node with children using the constructor from loc."
  [loc node children]
  ((:zip/make-node (meta loc)) node children))

(defn path
  "Return the ancestors of loc from the root to its parent."
  [loc]
  (:pnodes (second loc)))

(defn lefts
  "Return the siblings before loc, in tree order."
  [loc]
  (seq (:l (second loc))))

(defn rights
  "Return the siblings after loc, in tree order."
  [loc]
  (:r (second loc)))

;; Each frame keeps already visited siblings in a vector and leaves the
;; rest as a sequence. Moving right can consume a lazy branch incrementally.
(defn down
  "Move to the first child, or return nil if there are no children."
  [loc]
  (when (branch? loc)
    (when-let [kids (seq ((:zip/children (meta loc)) (node loc)))]
      (location loc (first kids)
                {:l [] :r (clojure.core/next kids)
                 :pnodes (conj (or (path loc) []) (node loc))
                 :ppath (second loc)}))))

(defn- rebuild-parent [loc kids]
  (let [parent (peek (path loc))
        above (:ppath (second loc))]
    (location loc (make-node loc parent kids)
              (when above (assoc above :changed? true)))))

(defn up
  "Move to the parent, rebuilding it after edits. Return nil at the root."
  [loc]
  (when (path loc)
    (let [frame (second loc)]
      (if (:changed? frame)
        (rebuild-parent loc (concat (:l frame) (cons (node loc) (:r frame))))
        (location loc (peek (path loc)) (:ppath frame))))))

(defn root
  "Return the entire tree including edits along the current path."
  [loc]
  (loop [here loc]
    (if-let [parent (up here)] (recur parent) (node here))))

(defn left
  "Move to the previous sibling, or return nil at the left edge."
  [loc]
  (when (lefts loc)
    (let [frame (second loc) l (:l frame)]
      (location loc (peek l) (assoc frame :l (pop l) :r (cons (node loc) (:r frame)))))))

(defn right
  "Move to the following sibling, or return nil at the right edge."
  [loc]
  (when-let [r (rights loc)]
    (let [frame (second loc)]
      (location loc (first r)
                (assoc frame :l (conj (:l frame) (node loc)) :r (clojure.core/next r))))))

(defn leftmost
  "Move to the first sibling, including loc itself."
  [loc]
  (if-let [l (lefts loc)]
    (location loc (first l)
              (assoc (second loc) :l [] :r (concat (rest l) (cons (node loc) (rights loc)))))
    loc))

(defn rightmost
  "Move to the last sibling, including loc itself."
  [loc]
  (if-let [r (rights loc)]
    (loop [l (conj (:l (second loc)) (node loc)) xs r]
      (if-let [more (clojure.core/next xs)]
        (recur (conj l (first xs)) more)
        (location loc (first xs) (assoc (second loc) :l l :r nil))))
    loc))

(defn replace
  "Replace the node at loc and stay at the same position."
  [loc node]
  (location loc node (assoc (second loc) :changed? true)))

(defn edit
  "Replace the current node with the result of applying f to it and args."
  [loc f & args]
  (replace loc (apply f (node loc) args)))

(defn- sibling-frame [loc]
  (when-not (path loc)
    (throw (ex-info "Cannot insert a sibling at the root" {:node (node loc)})))
  (assoc (second loc) :changed? true))

(defn insert-left
  "Insert item before the current node and stay on the current node."
  [loc item]
  (let [frame (sibling-frame loc)]
    (location loc (node loc) (assoc frame :l (conj (:l frame) item)))))

(defn insert-right
  "Insert item after the current node and stay on the current node."
  [loc item]
  (let [frame (sibling-frame loc)]
    (location loc (node loc) (assoc frame :r (cons item (:r frame))))))

(defn insert-child
  "Insert item as the first child of the current branch."
  [loc item]
  (replace loc (make-node loc (node loc) (cons item (children loc)))))

(defn append-child
  "Append item as the last child of the current branch."
  [loc item]
  (replace loc (make-node loc (node loc) (concat (children loc) [item]))))

(defn end?
  "Return true if a depth-first traversal has stepped past the final node."
  [loc]
  (= :end (second loc)))

(defn next
  "Advance in depth-first order. The terminal location retains the edited root."
  [loc]
  (if (end? loc)
    loc
    (or (down loc)
        (loop [here loc]
          (if-let [sibling (right here)]
            sibling
            (if-let [parent (up here)] (recur parent) [(node here) :end]))))))

(defn- last-descendant [loc]
  (loop [here loc]
    (if-let [child (down here)] (recur (rightmost child)) here)))

(defn prev
  "Move backwards in depth-first order, or return nil at the root."
  [loc]
  (if-let [sibling (left loc)] (last-descendant sibling) (up loc)))

(defn remove
  "Remove the current subtree and return its predecessor in depth-first order."
  [loc]
  (when-not (path loc)
    (throw (ex-info "Cannot remove the root" {:node (node loc)})))
  (if (lefts loc)
    (let [frame (second loc) l (:l frame)]
      (last-descendant
        (location loc (peek l) (assoc frame :l (pop l) :changed? true))))
    (rebuild-parent loc (rights loc))))
