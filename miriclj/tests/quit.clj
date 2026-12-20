;; keyword
:exit
:quit

;; finish
(try (miriclj/quit) (finally (println :cleanup))) (println :after-quit)
(println :next-line)

;; status
(let [finish miriclj/exit] (try (finish 23N) (finally (println :cleanup))))

;; main
(defn -main [] (miriclj/quit 17))

;; invalid
(miriclj/quit 256)
(miriclj/exit "7")
(miriclj/quit 1 2)
