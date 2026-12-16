(ns build.problems)

(defmacro wrap [expression] (list 'check expression))
(defmacro check [expression]
  (throw (ex-info "Build argument" {:expression expression})))

(defn test-before-packing []
  (throw (ex-info "Build initializer" {})))
