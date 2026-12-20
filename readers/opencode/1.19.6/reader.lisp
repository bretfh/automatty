(opencode
  :programs ("opencode")
  :versions ("1.19.6")
  :version (:exec-path "/[^/]*opencode-linux-x64-([0-9.]+)/")
  :scenario ((:idle))
  :launch ("opencode")
  :screens
  ((:idle :widget :footer :lines 23 :match "^ *┃ +Ask anything… \".+\" *$" :means :idle)
   (:working :widget :footer :lines 5 :match "(?i)\\b(esc|ctrl\\+c) to interrupt *$" :means :working)))
