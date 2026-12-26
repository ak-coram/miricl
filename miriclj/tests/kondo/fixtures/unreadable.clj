(ns sample.live)
(defn by-value [x & args] [x args])
(def installed-value 42)
(defmacro waiting-macro [_form] nil)
