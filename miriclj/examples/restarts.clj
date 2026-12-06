(defn sale-total [missing-price]
  (let [prices {:lamp 18}
        price (fn [sku] (or (get prices sku) (missing-price sku)))]
    (+ (price :lamp) (price :bulb) (* 3 (price :cable)))))

(defn use-estimate [problem]
  (let [estimates {:bulb 2}]
    (when-let [price (get estimates (:sku (ex-data problem)))]
      (when-let [restart (find-restart :use-price problem)]
        (invoke-restart restart price)))))

(defn ^:miriclj/debug missing-price-condition [sku]
  (restart-case (error (ex-info "Missing unit price" {:sku sku}))
    (:use-price [price] price)
    (:waive-charge [] 0)))

(defn sale-with-conditions []
  (handler-bind [ExceptionInfo use-estimate]
    (sale-total missing-price-condition)))

(defn ^:miriclj/debug missing-price-throw [sku]
  (try (throw (ex-info "Missing unit price" {:sku sku}))
    (restart :use-price [price] price)
    (restart :waive-charge [] 0)))

(defn sale-with-try []
  (try (sale-total missing-price-throw)
    (handle ExceptionInfo problem (use-estimate problem))))

;; Run either sale against the same order and estimates.
(sale-with-conditions)
