;; This manifest has a quantity but no price for the cable.
(defn ^:miriclj/debug price-line [sku quantity prices]
  (let [unit-price (get prices sku)]
    (if (nil? unit-price)
      (throw (ex-info "Missing unit price" {:sku sku :quantity quantity}))
      (* quantity unit-price))))

(defn ^:miriclj/debug subtotal [order prices]
  (loop [lines (:lines order) paid 0]
    (if-let [[sku quantity] (first lines)]
      (recur (next lines) (+ paid (price-line sku quantity prices)))
      paid)))

(defn ^:miriclj/debug invoice [order prices]
  [(:id order) (subtotal order prices)])

(invoice {:id "A-17" :lines [[:lamp 2] [:cable 3]]}
         {:lamp 18})
