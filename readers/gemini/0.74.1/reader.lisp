(gemini
  :programs ("gemini" "/gemini-cli/dist/index.js" "/gemini-cli/bundle/gemini.js")
  :versions ("0.74.1")
  :version (:exec-path "/[^/]*google-gemini-cli-([0-9.]+)/")
  :scenario ((:trust))
  :launch ("gemini")
  :screens
  ((:trust :widget :footer :lines 23 :match "^ *│ +● 1\\. Trust folder [(].*[)] +│" :means :blocked)
   (:working :widget :footer :lines 6 :match "(?i)\\besc to cancel[) ]*$" :means :working)
   (:idle :widget :footer :lines 4 :match "^ *[│> ]+ *Type your message or @path/to/file[ │]*$" :means :idle)))
