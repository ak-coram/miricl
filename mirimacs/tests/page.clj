;; repl
(defn page-double [x] (* x 2))
(.setAttribute (.-body js/document) "data-clojure" (str (page-double 21)))
;; client
(page-double 21)
