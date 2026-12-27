(let [app (.getElementById js/document "app")
      title (.-title js/document)]
  (.setAttribute app "data-mcp-result" title)
  (println title)
  (+ 19 23))
