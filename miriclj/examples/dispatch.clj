;; A dispatch has a nested route, a radio crew, and an optional call sign.
(defn briefing
  [{{[origin & stops :as route] :stops} :route
    [lead & relief] :crew
    :keys [call-sign] :or {call-sign "standby"} :as dispatch}]
  [(:line dispatch) call-sign
   [origin (last stops) (dec (count route))]
   [lead (vec relief)]])

(mapv briefing
  [{:line :night :route {:stops ["Bath" "Bristol" "Cardiff"]}
    :crew ["Asha" "Ren" "Sol"] :call-sign "N7"}
   {:line :shuttle :route {:stops ["York" "Leeds"]} :crew ["Kit"]}])
