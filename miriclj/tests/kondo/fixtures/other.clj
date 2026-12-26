(ns sample.other
  (:require [sample.caller :as caller]))
(defn later [x] (caller/unknown x))
