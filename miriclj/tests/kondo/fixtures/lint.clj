(ns probe)
(def a {:a 1 :a 2})
#{:b :b}
(if a 123)
(cond true 1 false 2)
"🙂" {:a :b :a :c}
#_ {:discard 1 :discard 2} :done
(select-keys {})
{:owner/id' 1 :owner/id' 2}
#{\newline \newline}
#_{:clj-kondo/ignore [:unused-binding]} (let [unread 1] (select-keys {}))
#_{:clj-kondo/ignore [:invalid-arity]} (let [unread 1] (select-keys {}))
{"a\"b" 1 "a\"b" 2}
