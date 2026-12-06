;; A caller or the debugger can supply a missing price and finish the sale.
(defn ^:miriclj/debug unit-price [prices sku]
  (try
    (or (get prices sku)
        (throw (ex-info "Missing unit price" {:sku sku})))
    (restart :use-price [price] price)))

(let [prices {:lamp 18}
      estimates {:bulb 2}]
  (try
    (+ (unit-price prices :lamp)
       (unit-price prices :bulb)
       (* 3 (unit-price prices :cable)))
    (handle ExceptionInfo e
      (when-let [estimate (get estimates (:sku (ex-data e)))]
        (invoke-restart :use-price estimate)))))
