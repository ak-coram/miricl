(setq miricl-compiler:*compile-evaluations* :interpreted)
(defun terminal-unit-price (sku)
  (declare (optimize (debug 3)))
  (error "Missing price for ~A" sku))
(defun terminal-invoice (quantity)
  (declare (optimize (debug 3)))
  (* quantity (terminal-unit-price :cable)))
(restart-case (terminal-invoice 7)
  (supply-total (total) :report "Supply a replacement total." total)
  (supply-zero () :report "Use a zero total." 0))
L
D
list-locals
(error "invalid frame input")
(progn (write-line "checked caller") (values quantity (1+ quantity)))
U
so
down
supply
supply-t (list (* 6 quantity))
(defun terminal-break (amount)
  (declare (optimize (debug 3)))
  (break "Resume this call")
  (+ amount 2))
(terminal-break 97)
cont
(terminal-break 98)
0
(terminal-break 99)
top
(+ 100 2)
(miricl:quit)
