(ns test.js-definition
  (:require ["widget/client" :as w :refer [render]]
            ["private-kit" :as hidden]
            ["outside" :as outside]))
(w/render 1)
(render 2)
(let [render identity] (render 3))
"widget/client"
