;; Real Codex TUI in a temporary, trusted project. A loopback provider
;; requested printf atty-probe. We moved down once, then declined.
;; The temporary directory suffix is replaced with eight zeros.
(:corpus 1 :agent "codex" :version "0.177.1" :width 56 :height 32
 :steps ((:screen :permission :cut :observed :at 9972
          :saw (:screen :permission :question "Would you like to run the following command?"
         :context ("$ printf atty-probe" "Environment: local" "Reason: Allow printing the test marker?")
         :options ("Yes, proceed (y)"
                   "Yes, and don't ask again for commands that start with `printf atty-probe` (p)"
                   "No, and tell Codex what to do differently (esc)") :selected 0))
         (:screen :permission :cut :observed :at 10190
          :via (:press "Down") :sent ("[B")
          :saw (:screen :permission :question "Would you like to run the following command?"
         :context ("$ printf atty-probe" "Environment: local" "Reason: Allow printing the test marker?")
         :options ("Yes, proceed (y)"
                   "Yes, and don't ask again for commands that start with `printf atty-probe` (p)"
                   "No, and tell Codex what to do differently (esc)") :selected 1))
         (:screen :idle :cut :observed :at 11883
          :via (:press "ESC") :sent (""))))
