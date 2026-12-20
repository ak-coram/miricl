(defun failed-order () (declare (optimize (debug 3))) (error "order failed"))
(progn (dotimes (i 48) (warn "check order ~D" i)) (failed-order))
abort
(+ 39 3)
(miricl:quit)
