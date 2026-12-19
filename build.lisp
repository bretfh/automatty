;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-
(require :asdf)
(asdf:load-system :automatty)
;; the build says which commit it is; make passes what git describe said
(setf atty:*version* (or (sb-ext:posix-getenv "ATTY_VERSION") "unknown"))
(sb-ext:save-lisp-and-die
 (or (sb-ext:posix-getenv "ATTY_OUT") "atty")
 :executable t
 :save-runtime-options t
 :toplevel (lambda ()
             (sb-ext:disable-debugger)
             ;; The heap is sized for scrollback. Bound temporary allocations
             ;; independently so a burst of new panes triggers collection sooner.
             (setf (sb-ext:bytes-consed-between-gcs)
                   (* 1024 1024 #+(and linux x86-64) 16 #-(and linux x86-64) 64))
             (atty:main)
             (sb-ext:quit :unix-status 0)))
