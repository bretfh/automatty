;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(defpackage #:automatty
  (:use #:cl)
  (:import-from #:atty
                #-miser #:add-secret-detector #-miser #:secret-ranges
                #:defcommand #:run-command #:*client*
                #:pane-mode #:scroll-mode #:switchboard-mode #:note-mode
                #:configure #:setting #:settings
                #:add-hook #:remove-hook
                #:session-made #:window-made #:pane-started #:pane-ended
                #:client-attached #:client-detached #:server-saving #:server-restored
                #:show-note)
  (:import-from #:atty/mode
                #:define-key #:undefine-key #:global-set-key #:global-unset-key #:define-mode)
  (:export
   #-miser #:add-secret-detector #-miser #:secret-ranges
   #:defserver #:session #:window #:columns #:rows #:pane
   #-miser #:keepass-vault #-miser #:memory-vault
   #:defcommand #:run-command #:*client*
   #:define-key #:undefine-key #:global-set-key #:global-unset-key #:define-mode
   #:pane-mode #:scroll-mode #:switchboard-mode #:note-mode
   #:configure #:setting #:settings
   #:add-hook #:remove-hook
   #:session-made #:window-made #:pane-started #:pane-ended
   #:client-attached #:client-detached #:server-saving #:server-restored
   #:show-note))

(defpackage #:automatty/user
  (:use #:cl #:automatty))
