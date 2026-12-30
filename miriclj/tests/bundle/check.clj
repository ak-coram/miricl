(assert (= 'replay.app (ns-name *ns*)))
(assert (and *repl* (not *compile-files*)))
(assert (nil? *file*))
(assert (= [[:before 'replay.app "/entry.clj"]
            [:leaf 'replay.leaf "src/replay/leaf.cljc"]
            [:outer 'replay.outer "src/replay/outer.clj"]
            [:after 'replay.app "/entry.clj"]
            [:before-binding 'replay.app "/entry.clj"]
            [:bound 'replay.bound "src/replay/bound.clj"]]
           @events) @events)
(assert first-failed?)
(assert (= retry-result 2))
(assert (= [42 42 41] result [outer/answer answer direct/value]))
(assert (= (find-ns 'replay.leaf) (get (ns-aliases 'replay.outer) 'leaf)))
(assert (= (find-var 'replay.outer/answer) (get (ns-refers *ns*) 'answer)))
(assert (every? (loaded-libs) '[replay.outer replay.leaf]))
(let [value outer/retained
      item (second (:form value))]
  (assert (reader-conditional? value))
  (assert (tagged-literal? item))
  (assert (= (tagged-literal 'replay.outer/value [:replay.leaf/input "src/replay/outer.clj"]) item))
  (assert (= "#?(:demo  #replay.outer/value [::leaf/input \"src/replay/outer.clj\"] :default nil)"
             (pr-str value))))
:bundle-passed
