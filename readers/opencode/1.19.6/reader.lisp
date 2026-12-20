(opencode
  :programs ("opencode")
  :versions ("1.19.6")
  :version (:exec-path "/[^/]*opencode-linux-x64-([0-9.]+)/")
  :scenario ((:idle))
  :launch ("opencode")
  :screens
  ((:permission :widget :footer :lines 12 :match "^ *┃ +△ Permission required *$" :means :blocked)
   (:working :widget :footer :lines 2 :match "^ *[⬝■ ]+esc interrupt +tab agents +ctrl[+]p commands *$" :means :working)
   (:idle :widget :footer :lines 1 :match "^ *(?:[/~].*|[.]) +tab agents +ctrl[+]p commands *$" :means :idle)
   (:idle :widget :footer :lines 23 :match "^ *┃ +Ask anything… \".+\" *$" :means :idle)
   (:working :widget :footer :lines 5 :match "(?i)\\b(esc|ctrl\\+c) to interrupt *$" :means :working)))
