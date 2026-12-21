;; Look up the last seat in row B. Both axes start at zero.
(let ((seats #2A((:a1 :a2 :a3)
                 (:b1 :b2 :b3))))
  (aref seats 1 3))
