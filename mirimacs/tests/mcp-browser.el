;; Return the text entered through the page, then change the visible buffer.
(prog1 (buffer-substring-no-properties (point-min) (point-max))
  (insert " via MCP"))
