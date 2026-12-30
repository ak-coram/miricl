;;; forms
(ns layout.demo
  (:require [clojure.string :as str]
            [clojure.test :refer [is]]))
(defn describe
  ([value]
   (describe value nil))
  ([value suffix]
   (let [name (:name value)
         parts [name
                suffix]]
     ;; An unmatched delimiter in a comment (
     (if suffix
       (str/join " "
                 parts)
       name))))
(clojure.core/when ready
  (run one
       two))
(filter
 even?
 coll)
(-> x
    step
    end)
(do (start)
    (stop))
(cond
  ready :ok
  :else :wait)
(letfn [(run [x]
          (+ x
             1))
        (twice [x]
          (run (run x)))]
  (twice 42))
(reify Display
  (render [this x]
    (show this
          x)))
(try
  (compute)
  (catch :default error
    (recover error))
  (finally
    (finish)))
(λ🎵 one
    two)
;;; macros
(defmacro ^{:style/indent 1} wrap [x & forms]
  (throw :never-expand))
(wrap left
  (wrap right
    value))
(let [wrap list]
  (wrap left
        right))
(defmacro surround [value & body]
  nil)
(surround true
  (call first
        second))
(defmacro schedule
  {:style/indent [[:block 1]
                  [:inner 2 0]]}
  [steps & forms]
  nil)
(schedule [(step [x]
             (run x))]
  (start))
;;; readers
#?(:miriclj (let [k :ok]
              (k))
   :other (do
            (fallback)))
'#?(:miriclj (let [k :ok]
              k))
(^String f value
           more)
(^String
 f value
   more)
[#?@(:miriclj [a
               b]
     :default [c])]
#js {:tags #{:alpha
             :beta}
     :items [one
             two]}
#(if %
   (str %
        "!")
   :missing)
^{:first 1
  :second 2}
(def ^:private result
  '(when value
    first
    second))
;;; literals
(let [text "Keep
  this whitespace"
      pattern #"Keep
       this too"]
  #_"Preserve a newline
   in this discarded string"
  #_(discard
         ;; A comment inside the discarded form
      [x
       y])
  #opaque [one
      two]
  (str text pattern))
