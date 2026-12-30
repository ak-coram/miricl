;;; Real-number semantics and exceptional results  -*- lexical-binding: t; -*-
(list
 (list (frexp -8) (frexp -0.0) (ldexp 2.0 2000) (logb (ash 1 2000))
       (logb 0.0) (copysign 1.0 -0.0) (fround 2.5))
 (mapcar #'isnan (list (sqrt -1) (expt -2 0.5) (asin 2) (acos 2) (log -1) (/ 0.0 0)))
 (list (sqrt -0.0) (expt -2 -1) (atan 0 1) (log 1000 10))
 (let ((nan 1.0e+NaN)) (list (<= nan 1) (>= 1 nan) (< nan 0) (> 0 nan) (= nan nan)))
 (condition-case err (% 1.5 1) (wrong-type-argument (car err)))
 (condition-case err (round 1 0.0) (arith-error (car err)))
 (condition-case err (floor 1.0e+INF) (arith-error (car err))))
