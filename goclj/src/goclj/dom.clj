(ns goclj.dom (:require ["react" :as r]))

;; Only keyword tags become element names. Pass a component function
;; directly to React, so each component keeps its own hooks.
(defmacro h [tag props & children]
  `(r/createElement ~(if (keyword? tag) (name tag) tag) ~props ~@children))

;; Collect keyed children into one JS array in source order. The
;; collection and each child's expression are evaluated only once.
(defmacro elements [bindings child]
  `(let [items# #js []]
     (doseq ~bindings (.push items# ~child))
     items#))
