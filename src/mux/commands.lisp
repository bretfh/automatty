;;;; -*- Mode: Lisp; indent-tabs-mode: nil -*-

(in-package #:atty)

;;; What the keys do, and which keys do it.

(defun here () (watcher-session *client*))

(defun here-server () (or (watcher-server *client*) *server*))

(defcommand (detach :group sessions) ()
  "return to your terminal and keep all jobs running"
  (drop-watcher (here-server) *client* :detached))

(defcommand (browse-servers :group sessions) ()
  "browse servers and panes, then press q to return here"
  (if (watcher-desktop *client*)
      (send-message *client* '(:desktop-browse :servers))
      (drop-watcher (here-server) *client* :servers)))

(defcommand (server-attention :group agents) ()
  "review waiting panes across connected servers"
  (if (watcher-desktop *client*)
      (send-message *client* '(:desktop-browse :attention))
      (drop-watcher (here-server) *client* :attention)))

(defcommand (redraw :group asking) ()
  "draw the whole screen again"
  (when (here)
    (setf (watcher-shadow *client*) (tty:make-screen :width (watcher-cols *client*)
                                                      :height (watcher-rows *client*))
          (watcher-told *client*) nil
          (watcher-behind *client*) t)
    (send-hello *client*)))

(defun set-bar (watcher state)
  (setf (watcher-bar-p watcher) (if (eq state :toggle)
                                    (not (watcher-bar-p watcher))
                                    (and state t))))

(defcommand (bar-off :group asking) ()
  "hide the status bar"
  (set-bar *client* nil))

(defcommand (bar-on :group asking) ()
  "show the status bar"
  (set-bar *client* t))

(defcommand (toggle-bar :group asking) ()
  "show or hide the status bar"
  (set-bar *client* :toggle))

(defun set-rail (watcher state)
  (setf (watcher-rail-p watcher) (if (eq state :toggle)
                                     (not (if +desk+ (rail-shown-p (watcher-view watcher)) (watcher-rail-p watcher)))
                                     (and state t))))

(defcommand (rail-off :group asking) ()
  "hide the session sidebar"
  (set-rail *client* nil))

(defcommand (rail-on :group asking) ()
  "show the session sidebar"
  (set-rail *client* t))

(defcommand (toggle-rail :group asking) ()
  "show or hide the session sidebar"
  (set-rail *client* :toggle))

(defcommand (commands :group asking) ()
  "open the command palette and search by name"
  (open-palette *client* :commands))

(defun made-options (args)
  (if (keywordp (first args))
      (destructuring-bind (&key command directory name) args
        (values command (declared-directory *caller-directory* directory) name))
      (let* ((dashes (member "--" args :test #'string=))
             (before (ldiff args dashes))
             (words (or (rest dashes) (positional-args before "--name" "--directory" "--cwd"))))
        (values (and words (format nil "~{~A~^ ~}" words))
                (declared-directory *caller-directory*
                                    (or (option-value before "--directory") (option-value before "--cwd")))
                (option-value before "--name")))))

(defun made-pane (session pane)
  (when (and *command-line* pane)
    (format t "~&~A~%" (pane-address-of session pane)))
  pane)

(defcommand (split-right :group panes) (&rest options)
  "open a pane on the right [--name <name>] [--directory <dir>] [<command>]"
  (multiple-value-bind (command directory name) (made-options options)
    (made-pane (here) (watcher-split *client* :across command directory name))))

(defcommand (split-below :group panes) (&rest options)
  "open a pane below [--name <name>] [--directory <dir>] [<command>]"
  (multiple-value-bind (command directory name) (made-options options)
    (made-pane (here) (watcher-split *client* :down command directory name))))

(defcommand (next-pane :group panes) ()
  "move focus to the next pane in this window"
  (watcher-focus-next *client*))

(defcommand (close-pane :group panes) ()
  "close this pane and stop its program"
  (session-close-pane (here) (watcher-focus *client*)))

(defcommand (delete-other-panes :group panes) ()
  "close all other panes in this window and stop their programs"
  (session-delete-other-panes (here) (watcher-focus *client*)))

(defun open-session (server watcher &optional name command directory)
  "A new session, joined by WATCHER, started where its pane is."
  (let* ((focus (watcher-focus watcher))
         (session (add-session server (or command (server-command server))
                               :name (or name (unused-session-name server))
                               :rows (watcher-rows watcher)
                               :cols (watcher-cols watcher)
                               :directory (or directory (and focus (pane-directory focus))))))
    (join-session server watcher session)
    session))

(defcommand (new-session :group sessions) (&rest options)
  "start a session [--name <name>] [--directory <dir>] [<command>]"
  (multiple-value-bind (command directory name) (made-options options)
    (let ((session (open-session (here-server) *client* name command directory)))
      (made-pane session (first (session-panes session)))
      session)))

(defcommand (new-window :group windows) (&rest options)
  "open a window in this session [--name <name>] [--directory <dir>] [<command>]"
  (multiple-value-bind (command directory name) (made-options options)
    (made-pane (here) (first (window-panes (watcher-add-window *client* command directory name))))))

(defcommand (next-window :group windows) ()
  "show the next window"
  (watcher-cycle-window *client* 1))

(defcommand (previous-window :group windows) ()
  "show the previous window"
  (watcher-cycle-window *client* -1))

(defcommand (close-window :group windows) ()
  "ask before closing this window and stopping all its programs"
  (let ((session (here))
        (window (watcher-window *client*)))
    (confirm *client* "close this window and every program in it?"
             :yes (lambda (w)
                    (declare (ignore w))
                    (let ((now (window-now session window)))
                      (when now (session-close-window session now)))))))

(defun session-list (server &optional watcher)
  "Every session as the window chooser lists them: (name panes watching blocked
windows), the window shown being WATCHER's."
  (mapcar (lambda (s)
            (list (session-name s)
                  (length (session-panes s))
                  (count-if #'watcher-interactive (session-watchers s))
                  (count :blocked (session-panes s)
                         :key (lambda (p) (agent:agent-state (pane-agent p))))
                  (encode-windows s watcher)))
          (server-sessions server)))

(defcommand (switch-session :group sessions) ()
  "choose a session or one of its windows"
  (prompt-window *client* (session-list (here-server) *client*)))

(defcommand (clients :group sessions) ()
  "inspect attached clients. Enter follows a client and Ctrl+Enter detaches it"
  (open-palette *client* :clients))

(defcommand (switch-window :group windows) ()
  "choose a window. Tab lists its panes and Ctrl+Enter creates a window"
  (prompt-window *client* (session-list (here-server) *client*)))

(defcommand (rename-window :group windows) ()
  "rename this window. Tab switches to the pane name"
  (let ((session (here))
        (window (watcher-window *client*)))
    (prompt-window-name *client* session window)))

(defcommand (send-prefix :group asking) ()
  "send the prefix itself to the pane"
  (type-into-pane *client* (string +prefix+)))

(defcommand (rename-pane :group panes) (&optional address name)
  "rename the focused pane or specify <pane> <name>"
  (cond ((and address name)
         (multiple-value-bind (pane session) (address-pane address)
           (name-pane (here-server) (session-name session) (pane-id pane) name)
           (format t "~&~A is ~A~%" (pane-address-of session pane)
                   (if (plusp (length (string-trim " " name))) (string-trim " " name) "unnamed"))))
        (address
         (rename-pane (or *caller* (refuse 1 "which pane? atty rename-pane <pane> <name>")) address))
        (t
         (let* ((session (here))
                (pane (watcher-focus *client*)))
           (prompt-pane-name *client* (session-name session) (pane-id pane)
                             (pane-name pane) (pane-title pane)
                             :address (pane-address-of session pane))))))

(defcommand (send-keys :group panes) (address &rest keys)
  "send <pane> <key>... using literal text or key names such as RET, ESC and C-c"
  (let ((pane (address-pane address))
        (text (format nil "~{~A~}" (mapcar (lambda (k) (if (find #\Space k) k (agent:press-keys k))) keys))))
    (pane-push-log pane (now-ms) (actor-of *client* *caller*) :keys (length text))
    (pane-write pane text :utf-8)))

(defcommand (read-pane :group panes) (address &rest args)
  "print the visible text from <pane> [<lines>] [--plain]"
  (let* ((pane (address-pane address :capture))
         (words (positional-args args))
         (n (or (and (first words) (parse-integer (first words) :junk-allowed t)) 24)))
    (dolist (line (if (flag-p args "--plain")
                      (with-term (term pane) (plain-lines term n))
                      (with-term (term pane) (agent:last-lines term n))))
      (format t "~&~A~%" line))))

(defcommand (read-log :group panes) (address &optional n)
  "list who sent input to a pane, newest first"
  (let* ((pane (address-pane address))
         (n (or (and n (parse-integer (princ-to-string n) :junk-allowed t)) 20))
         (now (now-ms))
         (entries (mapcar (lambda (e) (encode-log-entry e now))
                          (subseq (pane-log pane) 0 (min n (length (pane-log pane)))))))
    (if entries
        (loop :for (nil actor verb summary outcome clock) :in entries
              :do (format t "~&~A  ~12A ~(~7A~) ~A~:[~;  refused~]~%"
                          (format-clock-hms clock) (caller-actor actor) verb
                          (if (eq verb :keys) (format nil "~D bytes" summary) (or summary ""))
                          (eq outcome :refused)))
        (format t "~&nobody has typed into ~A~%" address))))

(declaim (ftype (function (watcher string) t) prompt-session-name))
(defun prompt-session-name (watcher session)
  "What to call SESSION, on the line at the foot, starting from its name."
  (entry watcher "name" (format nil "session ~A" session) session
         :keep (lambda (typed w)
                 (let* ((server (watcher-server w))
                        (it (session-named server session)))
                   (if it
                       (let ((outcome (session-rename server w it typed)))
                         (unless (eq outcome t)
                           (show-note w "name" (rename-refused outcome typed))))
                       (show-note w "name" (format nil "no session is called ~A any more" session)))))))

(defun rename-refused (outcome new)
  (if (eq outcome :empty)
      "a session needs a name"
      (format nil "there is already a session called ~A" (string-trim " " new))))

(defcommand (rename-session :group sessions) (&optional name new)
  "rename this session or specify <old> <new>"
  (if new
      (let* ((server (here-server))
             (it (session-named server name)))
        (unless it (error "nothing is called ~A" name))
        (let ((outcome (session-rename server *client* it new)))
          (unless (eq outcome t) (refuse 1 (rename-refused outcome new)))
          (format t "~&~A is now ~A~%" name (string-trim " " new))))
      (when (watcher-session-name *client*)
        (prompt-session-name *client* (watcher-session-name *client*)))))

(defcommand (goto-blocked-pane :group agents) ()
  "focus the pane waiting longest for an answer on this server"
  (focus-oldest-blocked (here-server) *client*))

(defcommand (zoom-pane :group panes) ()
  "expand this pane to fill the window or restore the split view"
  (session-zoom-pane (here-server) *client*))

(defun mouse-modifiers ()
  "The modifiers held with what the mouse just did."
  (loop :for mod :in '(:shift :meta :ctrl)
        :when (getf *mouse-event* mod) :collect mod))

(defcommand (field-click :unlisted) ()
  "While entering text only the field's visible buttons are live."
  (let* ((field (watcher-field *client*))
         (hit (and field *mouse-position*
                   (button-at field (cdr *mouse-position*) (car *mouse-position*)))))
    (when hit
      (handle-button (first (watcher-overlays *client*)) (bar-button-runs hit) *client*))))

(defun pointer (what)
  (let ((button (or (getf *mouse-event* :button) :left)))
    (unless (and (eq what :press) (eq button :left)
                 (some (lambda (over) (overlay-clicked over (cdr *mouse-position*) (car *mouse-position*) *client*))
                       (watcher-overlays *client*)))
      (handle-pointer *client* what button (car *mouse-position*) (cdr *mouse-position*)
                      (mouse-modifiers)))))

(defcommand (mouse-pressed :unlisted) () (pointer :press))
(defcommand (mouse-dragged :unlisted) () (pointer :drag))
(defcommand (mouse-released :unlisted) () (pointer :release))

(defun scroll-by (amount)
  (let ((x (car *mouse-position*))
        (y (cdr *mouse-position*)))
    (scroll-pane *client* (or (and x y (pane-at *client* x y)) (watcher-focus *client*)) amount)))

(defun wheel (way)
  (let* ((x (car *mouse-position*)) (y (cdr *mouse-position*))
         (pane (watcher-focus *client*))
         (find (and (eq (watcher-mode *client*) 'scroll-mode)
                    (member way '(:up :down)) pane (eq pane (pane-at *client* x y))
                    (look-find (watcher-look *client* pane))))
         (at (getf find :at)))
    ;; After Return the same wheel gesture still follows matches. Stop at
    ;; the ends like the picker. Shift-wheel remains ordinary scrollback.
    (if at
        (when (if (eq way :up) (plusp at) (< (1+ at) (length (getf find :hits))))
          (search-pane (here-server) *client* nil nil nil (if (eq way :up) :next :back)))
        (handle-wheel *client* way x y (mouse-modifiers)))))

(defcommand (natural-scroll-up :group scrolling) ()
  "apply the mouse wheel up"
  (wheel :up))
(defcommand (natural-scroll-down :group scrolling) ()
  "apply the mouse wheel down"
  (wheel :down))
(defcommand (natural-scroll-left :group scrolling) ()
  "apply the mouse wheel left"
  (wheel :left))
(defcommand (natural-scroll-right :group scrolling) ()
  "apply the mouse wheel right"
  (wheel :right))

(defcommand (scroll-up :group scrolling) ()
  "scroll up"
  (scroll-by 1))
(defcommand (scroll-down :group scrolling) ()
  "scroll down"
  (scroll-by -1))
(defcommand (scroll-up-line :group scrolling) ()
  "scroll up three rows"
  (scroll-by 3))
(defcommand (scroll-down-line :group scrolling) ()
  "scroll down three rows"
  (scroll-by -3))
(defcommand (scroll-page-up :group scrolling) ()
  "scroll page up"
  (scroll-by :page-up))
(defcommand (scroll-page-down :group scrolling) ()
  "scroll page down"
  (scroll-by :page-down))
(defcommand (scroll-half-page-up :group scrolling) ()
  "scroll half page up"
  (scroll-by :half-up))
(defcommand (scroll-half-page-down :group scrolling) ()
  "scroll half page down"
  (scroll-by :half-down))
(defcommand (scroll-to-top :group scrolling) ()
  "scroll to top"
  (scroll-by :top))
(defcommand (scroll-to-bottom :group scrolling) ()
  "scroll to bottom"
  (scroll-by :bottom))

#-miser
(defcommand (toggle-pane-privacy :group panes) ()
  "toggle private mode in this pane. Leaving clears its screen and history"
  (let ((pane (watcher-focus *client*)) (server (here-server)))
    (when pane
      (unless (and (watcher-interactive *client*) (vault-control-client-p server *client*))
        (return-from toggle-pane-privacy (show-note *client* "Private pane" "Use an attached control client.")))
      (let ((private (on-pane pane
                       (lambda ()
                         (prog1 (toggle-private-mode pane)
                           (pane-show pane) (pane-look-soon pane))))))
        (dolist (watcher (all-watchers server)) (draw-again watcher))
        (show-note *client* "Pane privacy"
                   (cond ((and (server-saving server) (not (save-pane server pane (now-ms))))
                          "Changed live. Could not replace the previous saved pane.")
                         (private "Private. Attached viewers can still see this pane.")
                         (t "Off. The private screen and history were cleared.")))))))

(defcommand (toggle-scrollbars :group scrolling) ()
  "show or hide pane scrollbars"
  (setf (watcher-scrollbars-p *client*) (not (watcher-scrollbars-p *client*))))

(defcommand (reload-init :group asking) ()
  "reload init.lisp on this server"
  (let ((server (here-server)))
    (on-server server
               (lambda ()
                 #-miser (retire-server-vault server)
                 (load-user-init)
                 #-miser (install-server-vault server)
                 (make-declared server))))
  (destructuring-bind (text face) (init-load-note)
    (show-note *client* "atty" text :face face))
  (dolist (w (all-watchers (here-server))) (draw-again w)))

#-miser
(defun choose-secret-access (watcher pane vault name)
  "Keep the pane and vault the operator saw, even if focus or init changes."
  (let ((choices '(("Cancel") ("Allow once" . :once) ("Allow 15 minutes" . :15m)
                   ("Allow until pane closes" . :pane) ("Revoke read access" . :revoked))))
    (unless (secret-name-p name)
      (return-from choose-secret-access (show-note watcher "Secret access" "Invalid entry name.")))
    (open-prompt
     watcher (format nil "~A · pane :~D" name (pane-id pane)) (mapcar #'car choices)
     :chose
     (lambda (choice client)
       (let ((scope (cdr (assoc choice choices :test #'equal)))
             (server (watcher-server client)))
         (when scope
           (handler-case
               (progn
                 (unless (vault-control-client-p server client) (error "Not a control client."))
                 (sb-thread:with-mutex ((vault-lock vault))
                   (unless (and (eq vault (server-vault server)) (pane-running pane)
                                (not (pane-ended pane)) (find pane (all-panes server) :key #'cdr))
                     (error "Pane changed."))
                   (change-grant vault pane name scope))
                 (vault-notify server)
                 (show-note client "Secret access" (format nil "~A · ~A" name choice)))
             (error () (show-note client "Secret access" "Check the pane, vault and permissions.")))))))))

#-miser
(defcommand (secret-access :group agents) ()
  "grant or revoke a named secret for the focused pane"
  (let* ((server (here-server)) (vault (server-vault server))
         (pane (watcher-focus *client*)))
    (if (and vault pane (watcher-interactive *client*) (vault-control-client-p server *client*))
        (entry *client* "Secret access" (format nil "Entry name for pane :~D" (pane-id pane)) ""
               :keep (lambda (name watcher) (choose-secret-access watcher pane vault name)))
        (show-note *client* "Secret access" "Use an attached control client."))))

#-miser
(defcommand (lock-vault :group agents) ()
  "lock the password-protected KeePass database and cancel temporary access"
  (let ((server (here-server)))
    (handler-case
        (progn
          (unless (and (watcher-interactive *client*) (vault-control-client-p server *client*))
            (error "Not a control client."))
          (vault-administration server :lock nil)
          (vault-notify server)
          (show-note *client* "KeePass" "Database locked."))
      (error () (show-note *client* "KeePass" "Use a control client and a password-protected database.")))))
