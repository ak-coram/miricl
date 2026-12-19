;; A departure board points to the same train in two places.
;; Select "departures", then row 0. Go up twice and select "next".
;; Quit to compare the summary, one level of detail and the full graph.

(let* ((train (js:object "to" "Cegléd" "platform" 3))
       (board (js:object "station" "Kőbánya-Kispest"
                         "departures" (js:array train (js:object "to" "Szolnok" "platform" 5))
                         "next" train)))
  (format t "Summary  ~S~%~%" board)
  (describe board)
  (terpri)
  (js:pp board :width 48)
  (inspect board))
