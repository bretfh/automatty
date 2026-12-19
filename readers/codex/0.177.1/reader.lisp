(codex
  :programs ("codex")
  :versions ("0.177.1")
  :version (:exec-path "/[^/]*codex-([0-9]+\\.[0-9]+\\.[0-9]+)/")
  :launch ("codex")
  :submit :typed
  :screens
  ((:working :widget :footer :lines 8 :match "(?i)^\\s*• Working .*esc to interrupt" :means :working)
   (:idle :widget :prompt-input :means :idle
    :match "(?i)(?:^|\\s)(?:\\? for shortcuts(?:\\s+⚠\\s+\\d+ warnings?\\s+·\\s+f2 to view)?|tab to queue message)\\s*$")))
