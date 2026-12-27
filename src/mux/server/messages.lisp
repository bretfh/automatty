;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

(defvar *message-handlers* '()
  "Every message a client can send, in definition order: (TYPE SESSION-REQUIRED-P HANDLER).")

(defmacro define-message-handler (type lambda-list &body body)
  "Handle a message of TYPE from a client. LAMBDA-LIST destructures the message
after its type; SERVER, WATCHER and SESSION are bound in BODY. TYPE written as
(TYPE :session) is only handled once the watcher has joined a session, and
SESSION is non-nil in it."
  (destructuring-bind (type &rest options) (if (listp type) type (list type))
    `(setf *message-handlers*
           (append (remove ,type *message-handlers* :key #'first)
                   (list (list ,type ,(and (member :session options) t)
                               (lambda (server watcher session args)
                                 (declare (ignorable server watcher session))
                                 (destructuring-bind ,lambda-list args ,@body))))))))

(defun handle-message (server watcher form)
  "Dispatch FORM from WATCHER to its handler. Answers nil for a type nothing
here handles, or one that needs a session the watcher has not joined."
  #-miser
  (when (watcher-portal watcher)
    (return-from handle-message (vault-message server watcher form)))
  (let ((entry (assoc (first form) *message-handlers*))
        (session (watcher-session watcher)))
    (when (and entry (or (not (second entry)) session))
      (let ((*server* server))
        (funcall (third entry) server watcher session (rest form)))
      t)))

(define-message-handler :desktop ()
  (unless (watcher-session watcher)
    (setf (watcher-desktop watcher) t)
    (send-message watcher '(:desktop-ready 3))))

(defun desktop-ready-p (watcher)
  (and (watcher-desktop watcher) (eq (watcher-mode watcher) 'pane-mode)
       (null (watcher-menu watcher))))

(define-message-handler (:desktop-action :session) (what)
  (when (desktop-ready-p watcher)
    (let ((*client* watcher))
      (case what
        (:board (open-board watcher))
        (:help (browse-help))
        (:commands (commands))
        (:review (open-review watcher))
        (:find (find-in-pane))
        (:close-pane
         (let ((pane (watcher-focus watcher)))
           (confirm watcher (format nil "Close ~A and stop its program?" (pane-display-name pane))
                    :yes (lambda (w)
                           (declare (ignore w))
                           (when (member pane (session-panes session))
                             (session-close-pane session pane))))))
        (:window (watcher-add-window watcher (default-shell)))
        (:split (watcher-split watcher :across (default-shell)))))))

(define-message-handler (:desktop-peek :session) (serial name kind id)
  ;; Resolve identities on every request. No focus change, input or subscription.
  (when (and (desktop-ready-p watcher) (integerp serial))
    (let* ((owner (find name (server-sessions server) :key #'session-name :test #'equal))
           (window (and owner (case kind
                                (:session (first (session-windows owner)))
                                (:window (find id (session-windows owner) :key #'window-id)))))
           (pane (cond (window (first (window-panes window)))
                       ((and owner (eq kind :pane)) (find-pane server name id))))
           (screen (and pane (pane-screen-of watcher (cons name (pane-id pane)) 7))))
      (send-message watcher
        (list :desktop-peek serial
              (when screen
                (list :name (pane-display-name pane) :session name
                      :lines (loop for y below (tty:screen-height screen)
                                   for line = (string-right-trim " " (term:row-text (tty:screen-row screen y)))
                                   collect (subseq line 0 (min 160 (length line)))))))))))

(define-message-handler (:desktop-agent :session) (name id intent)
  (let ((pane (find-pane server name id)))
    (when (and pane (desktop-ready-p watcher))
      (let ((*client* watcher))
        (case intent
          (:visit (focus-pane server watcher name id))
          (:review (when (eq :blocked (agent:agent-state (pane-agent pane)))
                     (open-review watcher (cons name id)))))))))

(define-message-handler (:desktop-move-window :session) (name from to)
  ;; Reorder by identity on the session owner. Ignore a stale drag after
  ;; switching sessions or closing either window.
  (when (and (desktop-ready-p watcher) (equal name (session-name session)))
    (on-server server
      (lambda ()
        (let* ((windows (session-windows session))
               (start (position from windows :key #'window-id))
               (end (position to windows :key #'window-id)))
          (when (and start end (/= start end))
            (let ((others (remove from windows :key #'window-id)))
              (setf (session-windows session)
                    (append (subseq others 0 end) (list (nth start windows)) (nthcdr end others))))))))))

(define-message-handler (:desktop-window :session) (id)
  (let ((window (find id (session-windows session) :key #'window-id)))
    (when (and window (desktop-ready-p watcher)) (setf (watcher-window watcher) window))))

(define-message-handler (:desktop-zoom :session) (id)
  (when (desktop-ready-p watcher)
    (let ((target (find id (views-in (watcher-geometry watcher))
                        :key (lambda (v) (pane-id (view-pane v))))))
      (when target
        (setf (watcher-focus watcher) (view-pane target))
        (session-zoom-pane server watcher)))))

(define-message-handler (:desktop-focus :session) (id)
  (when (desktop-ready-p watcher)
    (let ((pane (find id (session-panes session) :key #'pane-id)))
      (when pane (setf (watcher-focus watcher) pane)))))

(define-message-handler :want (name)
  (setf (watcher-wanted-session watcher) name))

(define-message-handler :attach (rows cols takes)
  (watcher-resize watcher rows cols takes)
  (let ((want (session-named server (watcher-wanted-session watcher))))
    (if want
        (join-session server watcher want)
        (drop-watcher server watcher :no-such-session))))

;; A directory selection can outlive the server that supplied it. Never
;; fall back to the default session or follow an id into a new generation.
(define-message-handler :visit (name generation id rows cols takes &optional review)
  (if (and (stringp generation) (equal generation (server-generation server))
           (find-pane server name id))
      (progn
        (watcher-resize watcher rows cols takes)
        (focus-pane server watcher name id)
        ;; Never stage or send a directory snapshot. Re-read the live
        ;; question on the owning server after checking the target.
        (when (and review +desk+ (eq :blocked (agent:agent-state (pane-agent (find-pane server name id)))))
          (on-watcher watcher (lambda ()
                                (let ((*client* watcher))
                                  (open-review watcher (cons name id)))))))
      (drop-watcher server watcher :no-such-session)))

(define-message-handler :open (name command directory rows cols takes &optional pane-name)
  ;; join NAME, making it first when it is not there. One message, so the
  ;; asking and the making are one step here: two clients opening the same
  ;; new name get one session, not two, and not an error
  (watcher-resize watcher rows cols takes)
  (let ((session (or (and name (session-named server name))
                     (handler-case
                         (let ((made (add-session server (or command (server-command server))
                                                  :name (or name (unused-session-name server))
                                                  :rows (watcher-rows watcher)
                                                  :cols (watcher-cols watcher)
                                                  :directory directory)))
                           (when pane-name
                             (let ((pane (first (session-panes made))))
                               (on-pane pane (lambda () (setf (pane-name pane) pane-name)))))
                           made)
                       (error (e)
                         (drop-watcher server watcher (princ-to-string e))
                         nil)))))
    (when session
      (join-session server watcher session))))

(define-message-handler :since-prompt (name id)
  (let ((pane (find-pane server name id))
        (now (now-ms)))
    (send-message watcher
          (list :since-prompt name id
                (and pane
                     (let ((prompted (find :prompt (pane-log pane) :key #'third)))
                       (list (agent:agent-state (pane-agent pane))
                             (and prompted (- now (first prompted)))
                             (encode-history (pane-agent pane) now))))))))

(define-message-handler :go (name)
  (let ((want (session-named server name)))
    (when want (join-session server watcher want))))

(define-message-handler :sessions ()
  (send-message watcher (list :these (session-list server watcher))))

(define-message-handler :restart (&optional successor)
  (if (not (checkpoint-ready-p server))
      (send-message watcher '(:save-failed))
      (progn
        ;; everybody attached is told it is a restart, so they wait for the
        ;; server to be back rather than taking it for gone
        ;; a server that is a program starts its successor itself on the way
        ;; out, so whoever asked can go away, or be interrupted, without the
        ;; server being lost between the old one and the new; one loaded into
        ;; a lisp cannot, and the asker starts it. The successor is the atty
        ;; that asked when it says which it is: under guix or nix this
        ;; program's own path is the old store item, and what is on PATH is
        ;; the new one
        (let ((asked successor))
          (setf (server-successor server)
                (or (and (executable-p asked) asked) (executable-path))))
        (dolist (session (server-sessions server))
          (dolist (w (session-watchers session))
            (send-message w (list :bye :restarting (server-successor server)))))
        (send-message watcher (list :restarting (server-successor server)))
        (setf (server-running server) nil))))

(define-message-handler :knock ()
  ;; An attached client can reconnect as soon as it receives :bye. Do
  ;; not let this outgoing server answer a readiness probe in that gap.
  (when (and (server-running server) (not (server-successor server)))
    (send-message watcher (list :here (server-path server) :one-server *version*
                                (lisp-implementation-type) (server-generation server)))))

(define-message-handler :settings ()
  (send-message watcher (list :settings (encode-settings))))

(define-message-handler :agents ()
  (send-message watcher (list :agents (agent-rows server session))))

(define-message-handler :who (tty)
  (setf (watcher-tty watcher) (and (stringp tty) tty))
  ;; a tty said after attaching is a change to what is listed; one
  ;; said before is told with the attaching
  (when (watcher-interactive watcher) (send-client-list server)))

(define-message-handler :agent-prompt (name id text &optional caller-pane)
  (let ((pane (find-pane server name id)))
    (let ((said (if pane
                      (prompt-pane server pane text (actor-of watcher caller-pane))
                      :gone)))
      (send-message watcher (list :agent-prompted name id said
                          (and (eq said t) (agent:agent-reader (pane-agent pane))
                               (agent:agent-turn (pane-agent pane))))))))

(define-message-handler :agent-act (name id action &optional argument expected)
  ;; A v0.1.8 client silently drops --question. It is impossible to tell
  ;; that request apart from an intentional immediate action here.
  (if (and (member action '(:approve :approve-always :deny :choose))
           (not (and (stringp expected) (plusp (length expected)))))
      (send-message watcher (list :agent-acted name id action :stale))
      (act-on-pane server watcher name id action argument expected)))

(defun activate-readers (server readers)
  (setf (server-previous-readers server) (list agent:*readers*)
        agent:*readers* readers)
  (dolist (session (server-sessions server))
    (dolist (pane (session-panes session))
      (on-pane pane
               (lambda ()
                 (when (getf (pane-privacy pane) :agent-access t)
                   (agent:agent-become (pane-agent pane) :title (pane-title pane)
                                       :command (pane-command pane)
                                       :programs (pane-programs pane)
                                       :paths (pane-paths pane)))
                 (pane-look-soon pane))))))

(define-message-handler :readers-load (texts)
  ;; Build against the previous immutable list. Publish only a complete batch.
  (multiple-value-bind (loaded refused readers)
      (let ((agent:*readers* agent:*readers*))
        (multiple-value-bind (loaded refused) (agent:register-reader-texts texts)
          (values loaded refused agent:*readers*)))
    (when (and loaded (null refused)) (activate-readers server readers))
    (send-message watcher (list :readers-loaded (unless refused loaded) refused))))

(define-message-handler :readers-rollback ()
  (let ((previous (server-previous-readers server)))
    (when previous
      (activate-readers server (first previous))
      (setf (server-previous-readers server) nil))
    (send-message watcher (list :readers-restored (and previous t)))))

(define-message-handler :review-answer (generation name id question n)
  ;; This is a one-shot request from the directory. Never fall back to
  ;; typing a number into an unknown program or a replacement daemon.
  (let ((pane (find-pane server name id)))
    (cond
      ((not (and pane (equal generation (server-generation server))
                 (stringp question) (plusp (length question)) (integerp n)))
       (send-message watcher (list :answered name id n :stale)))
      #-miser
      ((vault-question-id question)
       (send-message watcher
                     (list :answered name id n
                           (if (vault-control-client-p server watcher)
                               (decide-vault-request server id question n) :stale))))
      ((agent:agent-reader (pane-agent pane))
       (answer-pane server watcher name id n nil question))
      (t (send-message watcher (list :answered name id n :stale))))))

(define-message-handler :agent-events (generation after)
  (when (and (or (null generation) (stringp generation)) (integerp after) (>= after 0))
    (send-message watcher (list :agent-events (event-page server generation after)))))

(define-message-handler :panes ()
  (send-message watcher (list :panes (pane-rows server (now-ms)) :guarded-actions *version*)))

(defun pane-by-address (server address)
  "Resolve a caller by server-local :id or legacy position, returning pane and session."
  (let ((id (server-pane-id address)))
    (loop :for session :in (server-sessions server)
          :for pane := (if id
                           (find id (session-panes session) :key #'pane-id)
                           (find address (session-panes session)
                                 :key (lambda (p) (pane-address-of session p)) :test #'equal))
          :when pane :return (values pane session))))

(defun caller-terminal (server here)
  (let ((pane (and here (pane-by-address server here))))
    (flet ((latest (test)
             (let ((best nil))
               (dolist (s (server-sessions server) best)
                 (dolist (w (session-watchers s))
                   (when (and (watcher-interactive w) (wire-open (watcher-wire w)) (funcall test w)
                              (or (null best) (> (watcher-typed-at w) (watcher-typed-at best))))
                     (setf best w)))))))
      (if pane
          (or (latest (lambda (w) (eq pane (watcher-focus w))))
              (latest (lambda (w) (assoc pane (watcher-fits w)))))
          (latest (constantly t))))))

(define-message-handler :run (name arguments &optional here directory)
  (let ((does (gethash name *commands*))
        (out (make-string-output-stream))
        (status t)
        ;; A desktop is already attached. Only a separate CLI invocation
        ;; needs us to infer which view the caller intended.
        (terminal (and (not (watcher-desktop watcher))
                       (not (gethash name *unlisted*)) (caller-terminal server here))))
    (unless (or terminal (watcher-session watcher))
      (multiple-value-bind (pane there) (and here (pane-by-address server here))
        (let ((session (or there (first (server-sessions server)))))
          (when session
            (setf (watcher-session watcher) session
                  (watcher-view watcher) (view-like (seed-for session nil)))
            (when pane
              (view-place session (watcher-view watcher) (window-of session pane) pane nil))))))
    (if (null does)
        (send-message watcher (list :ran nil :no-command))
        (flet ((run ()
                 (let ((*standard-output* out)
                       (*caller* here)
                       (*caller-directory* directory)
                       (*command-line* (not (watcher-desktop watcher))))
                   (handler-case (apply does arguments)
                     (refused (e)
                       (setf status (refused-code e))
                       (when (plusp (length (refused-text e)))
                         (format out "~&atty: ~A~%" (refused-text e))))
                     (error (e)
                       (setf status 1)
                       (format out "~&atty: ~A~%" e))))))
          (on-watcher (or terminal watcher) #'run :wait t)
          (send-message watcher (list :ran (get-output-stream-string out) status))))))

(define-message-handler :detach ()
  (drop-watcher server watcher))

(define-message-handler :stop ()
  (if (checkpoint-ready-p server)
      (setf (server-running server) nil)
      (send-message watcher '(:save-failed))))

(define-message-handler (:desktop-input :session) (text)
  ;; SDL commits characters. The mode editor consumes those characters,
  ;; whereas a PTY takes the UTF-8 bytes, carried in a byte string.
  (when (and (watcher-desktop watcher) (stringp text))
    (let ((top (first (watcher-overlays watcher))))
      (handle-input watcher
                    (if (and top (not (overlay-passes-keys-p top)))
                        text
                        (sb-ext:octets-to-string (sb-ext:string-to-octets text :external-format :utf-8)
                                                 :external-format :latin-1))))))

(define-message-handler (:keys :session) (text)
  (handle-input watcher text))

(define-message-handler (:resize :session) (rows cols)
  (watcher-resize watcher rows cols (watcher-takes watcher))
  (setf (watcher-shadow watcher) (tty:make-screen :width (watcher-cols watcher)
                                                  :height (watcher-rows watcher))
        (watcher-told watcher) nil
        (watcher-behind watcher) t)
  (send-hello watcher)
  (send-client-list server))

(defun read-messages (server watcher)
  "Read what the client said and act on it.

A message this server cannot make sense of is passed over.
A client is not always the same build as the server it reached: it is the one
that was just started, and the server has been running since whenever. One
message it does not know must not take down the sessions everybody else is
looking at."
  (let ((wire (watcher-wire watcher)))
    (if (null (wire-receive wire))
        (drop-watcher server watcher)
        (loop for form = (handler-case
                             (if (watcher-portal watcher)
                                 #-miser (wire-read-message wire #'parse-vault-message)
                                 #+miser nil
                                 (wire-read-message wire))
                           (error () (drop-watcher server watcher) nil))
              while form
              do (handler-case (handle-message server watcher form)
                   (error (e)
                     (format *error-output* "~&atty: ~S: ~A~%"
                             (and (consp form) (first form)) e)
                     (finish-output *error-output*)))
              while (wire-open wire)))))

(defun accept-watcher (server &optional portal)
  "Somebody has opened the socket. Which session they want is something they
have yet to say, so until they do they are the server's rather than any
session's."
  (let ((socket (handler-case (sb-bsd-sockets:socket-accept (or portal (server-socket server)))
                  (error () nil))))
    (when socket
      (let ((watcher (%make-watcher
                      :socket socket :portal portal
                      #-miser :secret-peer #-miser (when portal (peer-session socket))
                      :wire (make-wire (sb-bsd-sockets:socket-file-descriptor
                                        socket)
                                       socket))))
        (sb-ext:atomic-push watcher (server-pending-watchers server))
        (watcher-start server watcher)))))

#-miser
(define-message-handler :secret-admin (op args)
  ;; Only a trusted control client may approve requests.
  (send-message watcher
                (handler-case
                    (progn
                      (unless (vault-control-client-p server watcher)
                        (error "Use an external control terminal."))
                      (list :ok (vault-administration server op args)))
                  (error () '(:denied))))
  (vault-notify server))
