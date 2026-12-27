(asdf:defsystem "automatty-desktop"
  :description "The Automatty window"
  :depends-on ("lisp-graphics/ui" "atty/protocol" "lisp-graphics/app-sdl")
  :entry-point "automatty-desktop:start"
  :in-order-to ((asdf:test-op (asdf:test-op "automatty-desktop/test")))
  :serial t
  :components ((:file "package")
               (:file "connection")
               (:file "terminal")
               (:file "main")
               (:file "navigation")
               (:file "review")
               (:file "tools")
               (:file "automatty-desktop")))

(asdf:defsystem "automatty-desktop/test"
  :depends-on ("automatty-desktop")
  :components ((:file "test"))
  :perform (asdf:test-op (op system)
             (uiop:symbol-call :automatty-desktop :test-client)))
