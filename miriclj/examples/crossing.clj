;; Open the stack trace to see why the courier could not cross.
;; Compare the parcel data with the cause's bridge data.
(defn cross [bridge]
  (if (= bridge :east)
    (throw (ex-info "Bridge closed" {:bridge bridge :until "17:00"}))
    :delivered))

(defn deliver [parcel bridge]
  (try (cross bridge)
       (catch Exception cause
         (throw (ex-info "Delivery delayed" {:parcel parcel} cause)))))

(deliver 104 :east)
