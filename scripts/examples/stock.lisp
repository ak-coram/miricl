;; A low stock warning still lets the order go through.
;; Open Warning details to find the call that triggered it.
(macrolet ((reserve (available requested)
             (when (< (- available requested) 3)
               (warn "Time to reorder. Only ~D left." (- available requested)))
             (list '- available requested)))
  (reserve 10 8))
