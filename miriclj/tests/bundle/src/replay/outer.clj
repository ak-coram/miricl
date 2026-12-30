(ns replay.outer (:require [replay.leaf :as leaf]))
(replay.app/record! :outer)
(def answer (inc leaf/value))

;; Expand once in the required file. The FASL must carry the nested tag,
;; resolved keyword and original spelling into a VM without the source.
(defmacro preserved-input []
  (read-string {:read-cond :preserve}
    (str "#?(:demo  #replay.outer/value [::leaf/input " (pr-str *file*) "] :default nil)")))
(def retained (preserved-input))
