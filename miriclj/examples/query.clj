;; Let the host URL parser decode repeated keys. Pass a Clojure callback to JS.
(let [url (js/URL. "https://maps.example/track?tag=ice&tag=night+sky#north")
      params (.-searchParams url)
      tags (atom [])]
  (.forEach params (fn [value key _]
                     (when (= key "tag") (swap! tags conj value))
                     nil))
  (.set params "count" (str (count @tags)))
  [@tags (.-pathname url) (.-search url) (.-hash url)])
