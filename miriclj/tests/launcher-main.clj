(ns launcher.say-hello)
(defn -main [& args]
  (prn (vec args) (= args *command-line-args*))
  :unprinted)
