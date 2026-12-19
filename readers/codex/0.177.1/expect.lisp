;; Captured from codex-cli 0.177.1 in an empty HOME. The offline provider
;; has no listener. Escape interrupts the pending request. No model ran.
(:CORPUS 1 :AGENT "codex" :VERSION "0.177.1" :WIDTH 100 :HEIGHT 32 :ALT-SCREEN T
 :LAUNCH ("codex" "-c" "check_for_update_on_startup=false" "-c" "model_provider=\"offline\""
          "-c" "model_providers.offline={name=\"Offline\",base_url=\"http://127.0.0.1:1/v1\",wire_api=\"responses\"}"
          "-c" "model=\"offline\"")
 :STEPS ((:SCREEN :IDLE :CUT :OBSERVED :AT 7155)
         (:SCREEN :WORKING :CUT :OBSERVED :AT 10633 :VIA (:SUBMIT "test")
          :SENT ("test" ""))
         (:SCREEN :IDLE :CUT :OBSERVED :AT 11539 :VIA (:INTERRUPT) :SENT (""))))
