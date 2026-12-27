(defpackage #:automatty-desktop
  (:use #:cl)
  (:local-nicknames (#:ui #:lisp-graphics/ui)
                    (#:app #:lisp-graphics/app)
                    (#:core #:lisp-graphics/core)
                    (#:paint #:lisp-graphics/paint)
                    (#:tty #:atty/tty)
                    (#:term #:libatty))
  (:export #:main #:start))
