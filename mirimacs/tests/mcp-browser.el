;; Return the text entered through the page, then change the visible buffer.
(unless (string-prefix-p initial-scratch-message (buffer-string))
  (error "Missing initial scratch message"))
(prog1 (buffer-substring-no-properties (+ (point-min) (length initial-scratch-message)) (point-max))
  (insert " via MCP"))
