;;;; The public attachment API has no dependency on a running multiplexer.
(defpackage #:atty/protocol
  (:use #:cl)
  (:local-nicknames (#:tty #:atty/tty))
  (:export
   #:wire #:make-wire #:wire-fd #:wire-open #:wire-close #:wire-send
   #:wire-send-text #:wire-receive #:wire-read-message #:wire-flush
   #:wire-pending #:wire-in-bytes #:wire-out #:wire-end #:names-package
   #:encode-face #:decode-face #:encode-runs #:decode-runs-into-screen
   #:connect-wire #:call-with-wire #:wire-request #:request
   #:*server-name* #:server-name #:server-file-name #:socket-directory
   #:server-socket-path #:socket-path #:socket-present-p #:server-alive-p #:probe-socket
   #:inventory-paths #:default-shell #:cwd #:config-dir #:monotonic-ns #:now-ms
   #:endpoint #:make-endpoint #:endpoint-name #:endpoint-path #:endpoint-host
   #:endpoint-status #:endpoint-remote #:endpoint-ready-p #:endpoint-process
   #:endpoint-worker #:endpoint-paused #:endpoint-due #:endpoint-invalidated
   #:endpoint-seen #:endpoint-panes #:endpoint-version #:endpoint-arguments
   #:refresh-endpoints #:stop-forward #:start-forward #:server-endpoints
   #:server-rows #:attention-rows #:server-row-key))
