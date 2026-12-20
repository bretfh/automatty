(gemini
  :programs ("gemini" "/gemini-cli/dist/index.js" "/gemini-cli/bundle/gemini.js")
  :versions ("0.74.1")
  :version (:exec-path "/[^/]*google-gemini-cli-([0-9.]+)/")
  :scenario ((:trust))
  :launch ("gemini")
  :screens
  ((:trust :widget :footer :lines 23 :match "^ *│ +● 1\\. Trust folder [(].*[)] +│" :means :blocked)
   (:auth :widget :footer :lines 24 :match "^ *│ +(Enter Gemini API Key|● 2[.] Use Gemini API Key) +│" :means :blocked)
   (:permission :widget :footer :lines 12 :match "^ *│ +Allow execution of \\[Shell\\][?] +│" :means :blocked)
   (:working :widget :footer :lines 10 :match "(?i)[(]esc to cancel(, [0-9smh. ]+)?[)] *(?:[?] for shortcuts)? *$" :means :working)
   (:idle :widget :footer :lines 4 :match "^ *[│> ]+ *Type your message or @path/to/file[ │]*$" :means :idle)))
