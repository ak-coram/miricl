;; Dispatch on both objects. A comet inherits the rock collision rule.
(def bodies (derive (make-hierarchy) :body/comet :body/rock))
(defmulti encounter (fn [a b] [a b]) :hierarchy #'bodies)
(defmethod encounter [:body/ship :body/rock] [_ _] :raise-shields)
(defmethod encounter [:body/probe :body/rock] [_ _] :sample-dust)
(defmethod encounter :default [_ _] :coast)

(mapv (fn [[a b]] (encounter a b))
      [[:body/ship :body/comet] [:body/probe :body/comet]
       [:body/ship :body/probe]])
