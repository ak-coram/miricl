(ns probe)
(def a {:a 1 :b 2})
#{:b :a}
(if a 123 0)
(cond :else 1)
"🙂" {:a :b :d :c}
#_ {:discard 1 :discard 2} :done
(select-keys {:a 1} [:a])
'(select-keys 1)
'(if x 1)
(quote (cond true :x))
(let [select-keys identity] (select-keys {}))
#_:clj-kondo/ignore (select-keys {})
#?(:clj (select-keys {}) :miriclj 0)
