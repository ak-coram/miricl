;; shapes
(ns cider.xref-shapes)
(defprotocol Shape
  "Measure a shape."
  (surface [this]))
(defrecord Square [side]
  Shape
  (surface [_] (* side side)))
(deftype Point []
  Shape
  (surface [_] 0))
(deftype Label [])
(extend-type Label Shape (surface [_] 1))
(extend-protocol Shape
  String (surface [text] (count text))
  nil (surface [_] 0))
(def square (->Square 4))
(def square-class Square)
(def original Shape)
(def calls (atom 0))
(defn bump "Increase once.\nUsed from other namespaces." [x] (inc x))
(defn ^:private local-bump "Private caller." [x] (bump x))
(defn ^:redef live-bump [x] (inc x))
(def ^:dynamic *offset* 7)
(defmulti draw (fn [x] (swap! calls inc) x))
(defmethod draw :square [_] (swap! calls bump))
(defmethod draw [:label :text] [_] 0)
(defmethod draw String [_] 1)

;; consumer
(ns cider.xref-side (:require [cider.xref-shapes :as s :refer [Point bump]]))
(defprotocol Wall (surface [x]))
(definterface Border (outline []))
(def anonymous (reify s/Shape (surface [_] 16)))
(defmethod s/draw :point [_] 2)

;; replace-method
^:miriclj/debug (defmethod s/draw :square
                  [x]
                  (s/bump x))
(if false (defmethod s/draw :square [_] 0) nil)

;; callers
(defn through [x] (bump x))
(defn through-other [x] (s/live-bump x))
(defn ^:miriclj/debug inspected [x] (try (s/bump x) (finally nil)))
(defn higher ([] (map s/bump (range 3))) ([x] (s/live-bump x)))
(defn shadow [bump] [bump 's/bump (inc 3)])
(defn factory [] (fn [x] (s/bump x)))
(def nested (factory))
(def saved (with-meta through {:copied true}))
(def chosen (if true (fn [x] (s/bump x)) (fn [x] (s/live-bump x))))
(if false (defn skipped [x] (s/bump x)) nil)
(defn ^{:test (fn [] (s/bump 1))} checked [] (s/live-bump 1))

;; expansion
(def expansions (atom 0))
(defmacro emit-bump [x]
  (swap! expansions inc)
  (list 'cider.xref-shapes/bump x))
(defn emitted [x] (emit-bump x))
@expansions

;; expansions
@expansions

;; linked
(ns ^:miriclj/direct-linking cider.xref-linked (:require [cider.xref-shapes :as s]))
(defn frozen [] [(s/bump 1) (s/live-bump 1) s/*offset*])
(defn explicit [] (#'s/bump 1))
(ns cider.xref-side)

;; failed
(def through (do (throw (ex-info "No replacement" {})) (fn [x] (s/live-bump x))))

;; replace
(ns cider.xref-shapes)
(defn bump [x] (+ x 10))
(defn ^:redef live-bump [x] (+ x 20))
(ns cider.xref-side)
(defn through [x] (s/live-bump x))
[(cider.xref-linked/frozen) (cider.xref-linked/explicit) (saved 1) (through 1)]

;; reintern
(ns cider.xref-shapes)
(defn bump [x] (+ x 100))
(ns cider.xref-side)
[(saved 1) (s/bump 1)]

;; snapshot
(defmulti answer identity)
(defmethod answer :shared [_] shared-answer)
(defn via-key [flag] (if flag (via-key false) shared-answer))
(defn ^:miriclj/debug via-var [] (via-key false))
(def previous via-key)

;; restored
(defn via-key [_] 7)
[(via-var) (previous true)]

;; hidden
(defprotocol Internal (surface [x]))
(intern *ns* (with-meta 'Internal
               (sorted-map-by (fn [a b] (swap! s/calls inc) (compare a b))
                              :private true :doc "Hidden")) Internal)
(reset! s/calls 0)

;; methods
(remove-method s/draw :square)
(defmethod s/draw :label [_] 3)
(defmethod s/draw [:label :text] [_] 4)

;; clear-methods
(remove-all-methods s/draw)

;; calls
@s/calls

;; redefine
(ns cider.xref-shapes)
(defprotocol Shape "Measure again." (surface [this]))
(defrecord Square [side]
  Shape
  (surface [_] side))
(deftype Label [])
