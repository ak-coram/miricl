;; A departure board points to the same train in two places.
;; Select "departures", then row 0. Go up twice and select "next".
;; Quit to compare the summary, DESCRIBE and the two pretty printers.

(let* ((train (js:object "to" "Cegléd" "platform" 3))
       (board (js:object "station" "Kőbánya-Kispest"
                         "departures" (js:array train (js:object "to" "Szolnok" "platform" 5))
                         "next" train)))
  (let ((*print-pretty* nil))
    (format t "Summary  ~S~%~%" board))
  (describe board)
  ;; ANSI CL PPRINT expands the board inside an ordinary Lisp list.
  ;; Add (miricl:*cl-pprint-expand-js* nil) to the LET bindings for a compact board.
  (format t "~%Lisp report")
  (let ((*print-right-margin* 48))
    (pprint (list :board board :status :on-time)))
  (format t "~%~%JavaScript graph~%")
  (js:pprint board :width 48)
  (inspect board))
