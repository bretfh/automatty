(qwen
  :programs ("qwen" "/qwen-code/cli.js")
  :version (:exec-path "/[^/]*qwen-code-([0-9.]+)/")
  :versions ("0.14.5")
  :launch ("qwen")
  :submit :typed
  :scenario ((:auth :optional t) (:idle))
  :screens
  ((:auth :widget :footer :lines 19 :match "^ *│ +Select Authentication Method +│" :means :blocked)
   (:permission :widget :footer :lines 14 :match "^ *│ +Allow execution of: '.+'[?] +│" :means :blocked)
   (:waiting :widget :footer :lines 2 :match "^ *[^ ] +Waiting for user confirmation[.]+ *$" :means :blocked)
   (:working :widget :footer :lines 6 :match "[(][0-9]+s · esc to cancel[)] *$" :means :working)
   (:retry :widget :footer :lines 6 :match "^ *✕ +\\[API Error: .*Ctrl\\+Y to retry\\) *$" :means :blocked)
   (:idle :widget :footer :lines 5 :match "^ *> +Type your message or @path/to/file *$"
    :means :idle :input t)))
