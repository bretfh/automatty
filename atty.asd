(asdf:defsystem #:atty/pty
                :description "A pseudo terminal. SBCL only"
                :depends-on ((:require #:sb-posix))
                :serial t
                :pathname "src/pty/"
                :components ((:file "package")
                             (:file "pty" :if-feature :sbcl)
                             (:file "elsewhere" :if-feature (:not :sbcl))))

(asdf:defsystem #:atty/screen
                :description "Terminal cells, row differences and descriptor polling"
                :depends-on (#:libatty)
                :serial t
                :pathname "src/tty/"
                :components ((:file "package") (:file "poll") (:file "screen")))

(asdf:defsystem #:atty/protocol
                :description "The connection shared by Automatty clients and server"
                :depends-on (#:atty/screen (:require #:sb-posix) (:require #:sb-bsd-sockets))
                :serial t
                :pathname "src/mux/"
                :components ((:file "protocol") (:file "wire") (:file "endpoints")))

(asdf:defsystem #:atty/tty
                :description "Controlling the host terminal"
                :depends-on (#:atty/screen #:atty/pty (:require #:sb-posix))
                :serial t
                :pathname "src/tty/"
                :components ((:file "host")
                             (:file "keys")
                             (:file "encode")))

(asdf:defsystem #:atty/mode
                :description "Hierarchal keymaps that bind input to behavior"
                :depends-on ()
                :serial t
                :pathname "src/mode/"
                :components ((:file "key")
                             (:file "mode")))

(asdf:defsystem #:atty/ui
                :description "Widgets, and their styling and layout"
                :depends-on ()
                :serial t
                :pathname "src/ui/"
                :components ((:file "widget")
                             (:file "theme")
                             (:file "style")
                             (:file "layout")))

(asdf:defsystem #:atty/cells
                :description "A terminal as something widgets are drawn on"
                :depends-on (#:libatty #:atty/ui)
                :serial t
                :pathname "src/cells/"
                :components ((:file "cells")))

(asdf:defsystem #:atty/agent
                :description "What the program in a pane is doing"
                :depends-on (#:libatty #:cl-ppcre)
                :serial t
                :pathname "src/agent/"
                :components ((:file "package")
                             (:file "screen")
                             (:file "snapshot")
                             (:file "widgets")
                             (:file "reader")
                             (:file "corpus")
                             (:file "catalog")
                             (:file "agent")))

(asdf:defsystem #:atty/objc
                :description "Talking to Cocoa through objc_msgSend, with no C. SBCL on Apple silicon only"
                :serial t
                :pathname "src/objc/"
                :components ((:file "package")
                             (:file "objc")))

(asdf:defsystem #:atty
                :description "A terminal emulator and multiplexer"
                :author "Bret Horne"
                :license "GPL-3.0-or-later"
                :version "0.3.0"
                :depends-on (#:libatty #:atty/protocol #:atty/pty #:atty/tty #:atty/mode #:atty/ui #:atty/cells
                                  #:atty/agent
                                  (:feature (:and :darwin :arm64) #:atty/objc)
                                  (:require #:sb-posix)
                                  (:require #:sb-bsd-sockets)
                                  (:require #:sb-sprof))
                :serial t
                :pathname "src/mux/"
                :components ((:file "package")
                             (:file "command")
                             (:file "settings")
                             (:file "format")
                             (:file "socket")
                             (:file "vault" :if-feature (:not :miser))
                             (:file "update")
                             (:file "match")
                             (:file "pane")
                             (:file "privacy" :if-feature (:not :miser))
                             (:file "chrome")
                             (:file "view")
                             (:module "server" :serial t
                              :components ((:file "model")
                                           (:file "serialize")
                                           (:file "persist")
                                           (:file "windows")
                                           (:file "declared")
                                           (:file "updates")
                                           (:file "actions")
                                           (:file "mouse")
                                           (:file "frames")
                                           (:file "bar")
                                           (:file "desk")
                                           (:file "screen")
                                           (:file "watchers")
                                           (:file "broker" :if-feature (:not :miser))
                                           (:file "messages")
                                           (:file "loop")
                                           (:file "launch")
                                           (:file "cli")))
                             (:file "overlay")
                             (:file "input")
                             (:module "client"
                              :components ((:file "client")
                                           (:file "messages")
                                           (:file "cli")
                                           (:file "desktop" :if-feature (:not :miser))
                                           (:file "gui" :if-feature (:and :darwin :arm64))))
                             (:file "commands")
                             (:file "agents")
                             (:module "overlays"
                              :components ((:file "panes")
                                           (:file "note")
                                           (:file "asks")
                                           (:file "prompt")
                                           (:file "palette")
                                           (:file "queue")
                                           (:file "navigator")
                                           (:file "review")
                                           (:file "drawer")
                                           (:file "menu")
                                           (:file "reference")
                                           (:file "dropdown")
                                           (:file "scroll")
                                           (:module "board"
                                            :components ((:file "model")
                                                         (:file "draw")
                                                         (:file "commands")))))
                             (:file "desktop-panels")
                             (:file "keymap")
                             (:file "user")
                             (:file "readers")
                             (:file "bench")
                             (:file "setup")
                             (:file "workspaces")
                             (:file "secret" :if-feature (:not :miser))
                             (:file "servers")
                             (:file "main")))

(asdf:defsystem #:atty/all
                :description "Everything here"
                :depends-on (#:libatty #:atty/pty #:atty/tty #:atty/mode #:atty/ui #:atty/cells
                                  #:atty/agent #:atty #:automatty))

(asdf:defsystem #:atty/test
                :description "Atty's test suite"
                :depends-on (#:atty/all #:libatty/test #:fiveam)
                :serial t
                :pathname "tests/"
                :components ((:file "suite")
                             (:file "keys")
                             (:file "pty")
                             (:file "agent")
                             (:file "host")
                             (:file "screen")
                             (:file "encode")
                             (:file "wire")
                             (:file "seer")
                             (:module "server"
                              :components ((:file "loop")
                                           (:file "sessions")
                                           (:file "log")
                                           (:file "updates")
                                           (:file "windows")
                                           (:file "watchers")
                                           (:file "mouse")
                                           (:file "actions")
                                           (:file "cli")))
                             (:module "client"
                              :components ((:file "frames")
                                           (:file "bar")))
                             (:module "overlays"
                              :components ((:file "prompt")
                                           (:file "queue")
                                           (:file "board")
                                           (:file "drawer")
                                           (:file "note")))
                             (:file "cells")
                             (:file "view")
                             (:file "desk")
                             (:file "chrome")
                             (:file "prompt")
                             (:file "readers")
                             (:file "settings")
                             (:file "init")
                             (:file "state")
                             (:file "declared")
                             (:file "release"))
                :perform (asdf:test-op (o c)
                                       (uiop:symbol-call :atty/test :run-them)))
