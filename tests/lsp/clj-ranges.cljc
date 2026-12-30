(ns ranges.demo)

#?(:cljs
   (def browser-only
     ["λ🟢" :inactive])
   :miriclj
   (def ^{:doc "example"
          :private true} selected
     {:items [1 2]}))

(def quoted
  '[#?@(:miriclj [[:chosen]]
        :default [[:alternative]])
    #{:open
      :closed}])

#_(def discarded
    ;; Leave this text alone.
    #?(:default :ignored))

(defn ping [] :pong)
#_:clj-kondo/ignore #?(:miriclj (ping :ignored-call))
#?(:cljs (ping :inactive-call)
   :miriclj (ping :active-call))
