;; The first pair is the scheduled trip. The second is the delay.
;; Each pair should give hours and minutes.
(macrolet ((trip-minutes ((hours minutes) (extra-hours extra-minutes))
             (list '+ (* 60 (+ hours extra-hours)) minutes extra-minutes)))
  (trip-minutes (1 20) (15)))
