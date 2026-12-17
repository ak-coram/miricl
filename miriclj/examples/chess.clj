;; The worksheet already has chess.js. Require gives it the alias chess.
(require '["chess.js" :as chess])

(let [info (miriclj/js-describe-export "chess.js" "Chess")
      game (chess/Chess.)]
  (println "Orangutan Opening with" (:name info) "from" (:module info))
  ;; White's b-pawn and Black's e-pawn disappear in the bishop captures.
  (doseq [move ["b4" "e5" "Bb2" "Bxb4" "Bxe5" "Nf6"]]
    (.move game move))
  (println (.ascii game))
  (if (= "w" (.turn game)) "White to move." "Black to move."))
