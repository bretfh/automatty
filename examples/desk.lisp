;; A small workspace for the Automatty checkout.
;; Start the server with  atty -L studio start
;; Join the session with  atty -L studio attach work

(configure :desk t
           :theme :harbor
           :wheel-rows 3)

(defserver studio
  (session "work"
    (window "readers"
      (columns
        (pane "vim examples/desk.lisp" :name "editor")
        (pane "atty readers verify; exec sh" :name "replay")))
    (window "checks"
      (pane "sh" :name "tests")))

  (session "agents"
    (window "pair"
      (columns
        (pane "claude" :name "review")
        (pane "codex" :name "implementation"))))

  (session "docs"
    (window "guide"
      (pane "vim README.org" :name "guide"))))
