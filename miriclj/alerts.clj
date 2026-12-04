(def alert-types
  (-> (make-hierarchy)
      (derive :garden/frost :garden/weather)
      (derive :garden/rain :garden/weather)))

(defmulti garden-action :kind :hierarchy #'alert-types)

;; Rain inherits the weather response. Frost has a more specific method.
(defmethod garden-action :garden/weather [_] :check-forecast)
(defmethod garden-action :garden/frost [_] :cover-plants)
(defmethod garden-action :default [_] :log)

(mapv garden-action [{:kind :garden/rain}
                     {:kind :garden/frost}
                     {:kind :garden/heat}])
