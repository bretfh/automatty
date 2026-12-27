(codex
  :programs ("codex")
  :versions ("0.177.1")
  :version (:exec-path "/[^/]*codex-([0-9]+\\.[0-9]+\\.[0-9]+)/")
  :launch ("codex")
  :submit :typed
  :screens
  ((:permission :widget :choice :means :blocked :choose :digits
    :question "^Would you like to run the following command\\?$"
    :match "^Press enter to confirm or esc to cancel$"
    :actions (:approve (:option "^Yes, proceed \\(y\\)$")
              :approve-always (:option "^Yes, and don't ask again for commands that start with .+ \\(p\\)$")
              :deny (:option "^No, and tell Codex what to do differently \\(esc\\)$")))
   (:edit :widget :choice :means :blocked :choose :digits
    :question "^Would you like to make the following edits\\?$"
    :match "^Press enter to confirm or esc to cancel$"
    :actions (:approve (:option "^Yes, proceed \\(y\\)$")
              :approve-always (:option "^Yes, and don't ask again for these files \\(a\\)$")
              :deny (:option "^No, and tell Codex what to do differently \\(esc\\)$")))
   ;; A title alone can request attention but cannot authorize a keystroke.
   (:attention :widget :title :match "^\\[ [.!] \\] Action Required \\|" :means :blocked)
   ;; Folder access must be answered in the pane.
   (:trust :widget :footer :lines 1 :means :blocked
    :match "^\\s*enter continue · esc back · \\^c quit\\s*$")
   (:working :widget :footer :lines 8
    :match "(?i)^\\s*• (?:Working |Starting MCP servers \\(\\d+/\\d+\\): ).*esc to interrupt" :means :working)
   ;; The live editor hides the shortcuts footer while a draft is present.
   ;; A narrow status area can put the thread title and warnings on their own rows.
   (:draft :widget :draft :means :unknown :lines 3
    :match "(?i)^ *(?:gpt-\\S+|o[0-9]\\S*) +.+ +· +\\S.*(?: ·(?: +.*)?\\n +\\S.*)?(?:\\n *⚠ +\\d+ warnings? +· +f2 to view)? *$")
   (:idle :widget :prompt-input :means :idle
    :match "(?i)(?:(?:^\\s*← for agents|(?:^|\\s)\\? for shortcuts)(?:\\s+⚠\\s+\\d+ warnings?\\s+·\\s+f2 to view)?|(?:^|\\s)tab to queue message)\\s*$")))
