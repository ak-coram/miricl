;; Seven six-packs should give 42 bottles.
;; Evaluate this input. The written call passes a string instead of an integer.
;; Inspect QUANTITY and the whole FORM in the BOTTLES-IN expander.
;; Enter (list 7) as restart arguments and click STORE-VALUE.
;; Then remove the quotes around 7 in the last line and evaluate again.

(defmacro bottles-in (&whole form quantity)
  (declare (optimize (debug 3)))
  (check-type quantity (integer 1 *))
  (list '* quantity 6))

(defmacro order-soda (quantity)
  (list 'bottles-in quantity))

(order-soda "7")
