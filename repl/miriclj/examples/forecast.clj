;; The price feed is JSON. The browser parses it for the worksheet.
;; Compare the highlighted host call with the function that called it.
(defn read-price [feed]
  (js/JSON.parse feed))

(defn forecast [units feed]
  (* units (read-price feed)))

(forecast 8 "3.5 EUR")
