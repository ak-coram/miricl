;; The worksheet already has chess.js. REQUIRE-MODULE finds it locally.
(let* ((chess (js:require-module "chess.js"))
       (info (js:describe-export "chess.js" "Chess"))
       (game (js:new (js:property chess "Chess"))))
  (format t "Orangutan Opening with ~A from ~A~%" (getf info :name) (getf info :module))
  ;; White's b-pawn and Black's e-pawn disappear in the bishop captures.
  (dolist (move '("b4" "e5" "Bb2" "Bxb4" "Bxe5" "Nf6"))
    (js:invoke game "move" move))
  (write-line (js:from-js (js:invoke game "ascii")))
  (if (js:strict-equal (js:invoke game "turn") "w")
      "White to move."
      "Black to move."))
