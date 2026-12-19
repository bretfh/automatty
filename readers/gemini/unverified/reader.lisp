(gemini
  :programs ("gemini" "/gemini-cli/dist/index.js")
  :launch ("gemini")
  :screens
  ((:working :widget :footer :lines 6 :match "(?i)\\besc to cancel[) ]*$" :means :working)
   (:idle :widget :footer :lines 4 :match "^ *[│> ]+ *Type your message or @path/to/file[ │]*$" :means :idle)))
