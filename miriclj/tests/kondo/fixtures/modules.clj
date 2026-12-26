(ns sample.modules
  (:require ["app/ui" :as ui :refer [render missingRender] :default View]
            ["unavailable" :as absent :refer [laterRender]]
            ["empty" :as blank :default Guess]
            ["clojure.core" :as mock]))
(require '["worksheet" :as ws :refer [listen]])
(ws/send "app/ui")
(listen identity)
(ui/accessor)
(View)
(Guess)
(mock/map)
(.dynamic ui)
(js/console.log (laterRender))
(absent/unchecked)
(let [missingRender identity] (missingRender 1))
(render 1)
(ui/render (ui/nestedMissing))
["😀" (ui/renDer)]
(missingRender)
(blank/absent)
(map ui/missingCallback [])
(mock/first)
renderChoice
ViewChoice
