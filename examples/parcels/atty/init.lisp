(configure :desk t :theme :harbor :check-for-updates nil)

(defserver parcels
  :vault (let ((dir (uiop:getenv "PARCELS_VAULT_HOME")))
           (if dir
               (keepass-vault :database (format nil "~A/parcels.kdbx" dir)
                              :key-file (let ((path (format nil "~A/parcels.key" dir)))
                                          (when (probe-file path) path))
                              :entries '(("staging/dispatch" "dispatch")))
               (memory-vault)))
  (session "parcels"
    (window "api"
      (columns (pane nil :name "author" :secrets '((:request "staging/dispatch")))
               (rows (pane nil :name "requests"
                           :secrets '((:write "staging/dispatch") (:read "staging/dispatch")
                                      (:remove "staging/dispatch")))
                     (pane nil :name "tests"))))
    (window "review" (pane nil :name "reviewer" :secrets '((:request "staging/dispatch"))))
    (window "ministack" (pane "make stack; exec sh" :name "lambda"))))
