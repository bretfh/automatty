(configure :desk t :theme :harbor :check-for-updates nil)

(defserver parcels
  (session "parcels"
    (window "api"
      (columns (pane nil :name "author")
               (rows (pane nil :name "requests")
                     (pane nil :name "tests"))))
    (window "review" (pane nil :name "reviewer"))
    (window "ministack" (pane "make stack; exec sh" :name "lambda"))))
