;;;; One restricted Unix socket. Only the session leader assigned by the PTY
;;;; launcher identifies a pane. The client supplies neither a role nor a PID.
(in-package #:atty)

(defun server-vault (server)
  (and server (server-path server) (not *init-error*) (getf (cddr (declared-for server)) :vault)))

(defun declare-vault-roles (vault sessions)
  (when (and vault (not (typep vault 'secret-vault))) (error "Invalid vault."))
  (labels ((walk (node)
             (if (eq (car node) :pane)
                 (let* ((options (cddr node)) (rules (getf options :secrets))
                        (name (getf options :name)) (isolate (getf options :isolate)))
                   (when (or rules isolate)
                     (unless (and vault (secret-name-p name) (not (gethash name (vault-roles vault))))
                       (error "A scoped pane needs a server vault and a unique, stable name."))
                     (when (and isolate (not (eq isolate t)))
                       (destructuring-bind (&key project network programs) isolate
                         (declare (ignore network))
                         (unless (and (or (not project) (uiop:absolute-pathname-p project))
                                      (every #'uiop:absolute-pathname-p programs))
                           (error "Use absolute paths in :isolate."))))
                     (dolist (rule rules)
                       (destructuring-bind (action pattern) rule
                         (unless (and (member action '(:read :write :remove :request))
                                      (stringp pattern)
                                      (or (secret-name-p pattern)
                                          (and (uiop:string-suffix-p pattern "/*")
                                               (secret-name-p (subseq pattern 0 (- (length pattern) 2))))))
                           (error "Invalid secret rule for ~A" name))))
                     (setf (gethash name (vault-roles vault)) (list (second node) rules isolate))))
                 (mapc #'walk (getf (rest node) :parts)))))
    (dolist (session sessions)
      (dolist (window (getf (cddr session) :windows))
        (walk (getf (cddr window) :layout))))))

(defun vault-route (vault pane)
  (let ((role (and vault pane (gethash (pane-secret-role pane) (vault-roles vault)))))
    (and role (or (null (first role)) (equal (first role) (pane-command pane)))
         (eq (not (null (third role))) (pane-isolated pane)) role)))

(defun peer-parent (pid)
  ;; Agent shells can run in their own session. Walk actual process parents,
  ;; never a session number supplied by the client.
  #+linux (nth-value 1 (pty::group-of pid))
  #+darwin
  (let ((buf (make-array 64 :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (buf)
      (when (>= (pty::%proc-pidinfo pid 13 0 (sb-sys:vector-sap buf) 64) 8)
        (sb-sys:sap-ref-32 (sb-sys:vector-sap buf) 4)))))

(defun peer-session (socket)
  "Resolve the kernel's connecting PID immediately, before reading the message."
  #+(or linux darwin)
  (sb-alien:with-alien ((cred (sb-alien:array sb-alien:int 3))
                        (size sb-alien:unsigned-int #+linux 12 #+darwin 4))
    (when (zerop (sb-alien:alien-funcall
                  (sb-alien:extern-alien "getsockopt"
                    (function sb-alien:int sb-alien:int sb-alien:int sb-alien:int
                              sb-alien:system-area-pointer (* sb-alien:unsigned-int)))
                  (sb-bsd-sockets:socket-file-descriptor socket)
                  #+linux 1 #+darwin 0 #+linux 17 #+darwin 2
                  (sb-alien:alien-sap cred) (sb-alien:addr size)))
      (let ((pid (sb-alien:deref cred 0)))
        (when (plusp pid)
          (let ((sid (sb-alien:alien-funcall
                      (sb-alien:extern-alien "getsid" (function sb-alien:int sb-alien:int)) pid)))
            (when (plusp sid)
              (cons sid (loop repeat 48 for p = pid then (peer-parent p)
                              while (and p (> p 1) (/= p (sb-posix:getpid))) collect p)))))))))

(defun peer-pane (server peer)
  (loop for (nil . pane) in (all-panes server)
        when (member (pane-pid pane) peer) return pane))

(defun parse-vault-message (text)
  ;; The isolated endpoint accepts no Lisp reader syntax, symbols or forms.
  (let* ((first (position #\Newline text))
         (second (and first (position #\Newline text :start (1+ first))))
         (op (and first (find (subseq text 0 first)
                              '(:list :get :add :update :remove :request) :test #'string-equal))))
    (unless (and op second) (error "Invalid secret request."))
    (list op (unless (eq op :list) (subseq text (1+ first) second))
          (when (member op '(:add :update)) (subseq text (1+ second))))))

(defun vault-path-for (path)
  (format nil "~A/.secrets/~A/socket" (directory-namestring path) (file-namestring path)))

(defun close-vault-socket (server)
  (when (server-vault-socket server)
    (ignore-errors (sb-bsd-sockets:socket-close (shiftf (server-vault-socket server) nil)))
    (ignore-errors (delete-file (vault-path-for (server-path server))))))

(defun ensure-vault-socket (server)
  (when (and (server-vault server) (not (server-vault-socket server)))
    (let* ((path (vault-path-for (server-path server)))
           (socket (listen-on (ensure-directories-exist path :mode #o700))))
      (pty:close-on-exec (sb-bsd-sockets:socket-file-descriptor socket))
      (setf (sb-bsd-sockets:non-blocking-mode socket) t
            (server-vault-socket server) socket))))

(defun prepare-isolated-pane (server pane)
  "Expose only the secret socket, selected programs and an optional read-only project.
Fail closed on restore if the pane no longer has a matching declaration."
  (let* ((rule (vault-route (server-vault server) pane)) (options (third rule)))
    (setf (pane-launch-command pane) nil)
    (when (and options (executable-path))
      (destructuring-bind (&key project network programs) (unless (eq options t) options)
        (let ((args
                (append
                 (list "bwrap" "--unshare-all" "--die-with-parent" "--clearenv")
                 (when network '("--share-net"))
                 (when (probe-file "/gnu/store/") '("--ro-bind" "/gnu/store" "/gnu/store"))
                 (loop for dir in '("/usr" "/lib" "/lib64") when (probe-file dir)
                       append (list "--ro-bind" dir dir))
                 (list "--dev" "/dev" "--proc" "/proc" "--tmpfs" "/tmp"
                       "--dir" "/home/pane" "--dir" "/work"
                       "--ro-bind" "/bin/sh" "/bin/sh"
                       "--ro-bind" (executable-path) "/bin/atty"
                       "--ro-bind" (directory-namestring (vault-path-for (server-path server))) "/run/broker")
                 (loop for program in programs
                       append (list "--ro-bind" (namestring (truename program))
                                    (concatenate 'string "/tools/" (file-namestring program))))
                 (when project (list "--ro-bind" project "/work"))
                 (list "--setenv" "HOME" "/home/pane" "--setenv" "SHELL" "/bin/sh"
                       "--setenv" "PATH" "/bin:/tools:/usr/bin" "--setenv" "TERM" "xterm-256color"
                       "--setenv" "COLORTERM" "truecolor" "--setenv" "LANG" "C.UTF-8"
                       "--setenv" "ATTY_SECRET_SOCKET" "/run/broker/socket"
                       "--chdir" "/work" "--" "/bin/sh" "-c" (pane-command pane)))))
          (setf (pane-launch-command pane)
                (format nil "exec ~{~A~^ ~}" (mapcar #'pty::sh-quoted args))))))))

(defun secret-rule-p (vault pane action name)
  (loop for (verb pattern) in (second (vault-route vault pane))
        thereis (and (eq action verb)
                     (if (uiop:string-suffix-p pattern "/*")
                         (uiop:string-prefix-p (subseq pattern 0 (1- (length pattern))) name)
                         (equal name pattern)))))

(defun vault-audit (vault pane action name decision)
  (push (list (get-universal-time) (pane-secret-role pane) (pane-id pane) action name decision)
        (vault-history vault))
  (let ((last (nthcdr 127 (vault-history vault)))) (when last (setf (cdr last) nil))))

(defun grant-key (pane name) (list (pane-id pane) (pane-pid pane) name))

(defun read-permit (vault pane name)
  (let* ((key (grant-key pane name)) (grant (gethash key (vault-grants vault))))
    (cond ((eq grant :revoked) nil)
          ((integerp grant) (when (> grant (now-ms)) grant))
          (grant grant)
          ((secret-rule-p vault pane :read name) :declared))))

(defun vault-question (vault pane)
  (find (pane-id pane) (vault-pending vault) :key #'second))

(defun change-grant (vault pane name duration)
  (unless (or (secret-rule-p vault pane :request name)
              (secret-rule-p vault pane :read name))
    (error "Outside policy."))
  (setf (gethash (grant-key pane name) (vault-grants vault))
        (case duration
          (:once :once) (:pane :pane) (:revoked :revoked)
          (:15m (+ (now-ms) 900000))
          (t (error "Unknown duration."))))
  (setf (vault-pending vault)
        (remove-if (lambda (q) (and (= (second q) (pane-id pane)) (equal (third q) name)))
                   (vault-pending vault)))
  (vault-audit vault pane :grant name duration)
  "ok")

(defun forget-pane-access (server pane)
  (let ((vault (and (pane-secret-role pane) (server-vault server))))
    (when vault
      (sb-thread:with-mutex ((vault-lock vault))
        (setf (vault-pending vault)
              (remove (pane-id pane) (vault-pending vault) :key #'second))
        (maphash (lambda (key permit)
                   (declare (ignore permit))
                   (when (= (first key) (pane-id pane)) (remhash key (vault-grants vault))))
                 (vault-grants vault))))))

(defun queue-vault-request (vault pane name)
  (unless (secret-rule-p vault pane :request name) (error "Outside policy."))
  (let ((previous (vault-question vault pane)))
    (when previous
      (if (equal name (third previous)) (return-from queue-vault-request (first previous))
          (error "A request is already pending."))))
  (let ((id (format nil "vault-~A-~D" (vault-epoch vault) (incf (vault-serial vault)))))
    (push (list id (pane-id pane) name (now-ms) (pane-pid pane)) (vault-pending vault))
    id))

(defun vault-operation (vault pane op name value)
  (unless (vault-route vault pane) (error "No role."))
  (when (eq op :list)
    (return-from vault-operation
      (sort (loop for alias in (list-secrets vault)
                  when (or (read-permit vault pane alias)
                           (some (lambda (action) (secret-rule-p vault pane action alias))
                                 '(:request :write :remove)))
                    collect alias) #'string<)))
  (vault-entry vault name)
  (case op
    (:request (queue-vault-request vault pane name))
    (:get
     (let ((permit (read-permit vault pane name)))
       (unless permit (error "Read denied."))
       (prog1 (retrieve-secret vault name)
         (when (eq permit :once)
           ;; A one-use exception must not restore a revoked standing read.
           (setf (gethash (grant-key pane name) (vault-grants vault)) :revoked)))))
    ((:add :update)
     (unless (secret-rule-p vault pane :write name) (error "Write denied."))
     (store-secret vault name (valid-secret-line value) :update (eq op :update)) "ok")
    (:remove
     (unless (secret-rule-p vault pane :remove name) (error "Remove denied."))
     (remove-secret vault name)
     (setf (vault-pending vault) (remove name (vault-pending vault) :key #'third :test #'equal))
     (maphash (lambda (key permit)
                (declare (ignore permit))
                (when (equal name (third key))
                  (setf (gethash key (vault-grants vault)) :revoked)))
              (vault-grants vault))
     "ok")
    (t (error "Unknown operation."))))

(defun vault-notify (server)
  (dolist (w (all-watchers server))
    (when (watcher-session w) (draw-again w))))

(defun vault-message (server watcher form)
  ;; This socket never dispatches general multiplexer commands. Neither the
  ;; submitted form nor a provider's error may reach the diagnostic log.
  (let* ((vault (server-vault server)) (sid (watcher-secret-peer watcher))
         (pane (and sid (peer-pane server sid))))
    (send-message
     watcher
     (handler-case
         (destructuring-bind (op name &optional value) form
           (unless (and vault pane (pane-running pane) (not (pane-ended pane))
                        (or (eq op :list) (secret-name-p name)))
             (error "Denied."))
           (sb-thread:with-mutex ((vault-lock vault))
             (let ((result (handler-case
                               (progn
                                 (unless (eq vault (server-vault server)) (error "Reloaded."))
                                 (vault-operation vault pane op name value))
                             (error ()
                               (vault-audit vault pane (if (member op '(:get :list :request :add :update :remove))
                                                           op :invalid) name :denied)
                               (error "Denied.")))))
               (vault-audit vault pane op name :ok)
               (list :ok result))))
       (error () '(:denied))))
    (when (member (car form) '(:request :remove)) (vault-notify server))
    t))

(defun mark-vault-requests (server rows now)
  "Use the same pending decision in Review, the board and server inventories.
Keep the pane's program identity. Its own prompt is visible again after review."
  (let ((vault (server-vault server)))
    (dolist (q (and vault (vault-pending vault)))
      (let ((row (find (second q) rows :key (lambda (r) (getf r :id)))))
        (when row
          (setf (getf row :known) t (getf row :state) :blocked
                (getf row :state-source) :vault (getf row :question-id) (first q)
                (getf row :can-review) t (getf row :for) (max 0 (- now (fourth q)))
                (getf row :asks)
                (list :subject (format nil "Read secret ~A?" (third q))
                      :detail (list (format nil "All processes in pane :~D share this access." (second q)))
                      :options '((1 "Allow once") (2 "Allow 15 minutes") (3 "Deny")))))))))

(defun vault-control-client-p (server watcher)
  (let ((peer (and watcher (watcher-socket watcher) (peer-session (watcher-socket watcher)))))
    (and peer (not (peer-pane server peer)))))

(defun vault-question-id (expected)
  (let ((id (if (consp expected) (third expected) expected)))
    (and (stringp id) (uiop:string-prefix-p "vault-" id) id)))

(defun decide-vault-request (server pane-id ticket choice)
  (let ((vault (server-vault server)))
    (unless vault (return-from decide-vault-request :stale))
    (sb-thread:with-mutex ((vault-lock vault))
      (let* ((q (find ticket (vault-pending vault) :key #'first :test #'equal))
             (pane (and q (cdr (find (second q) (all-panes server)
                                     :key (lambda (p) (pane-id (cdr p))))))))
        (unless (and pane (or (null pane-id) (= pane-id (second q)))
                     (= (pane-pid pane) (fifth q)) (pane-running pane) (not (pane-ended pane))
                     (eq vault (server-vault server)))
          (return-from decide-vault-request :stale))
        (case choice
          ((1 2) (change-grant vault pane (third q) (if (= choice 1) :once :15m)))
          (3 (setf (vault-pending vault) (remove q (vault-pending vault)))
             (vault-audit vault pane :request (third q) :denied))
          (t (return-from decide-vault-request :no-such-option)))))
    (vault-notify server)
    t))

(defun vault-administration (server op args)
  (let ((vault (server-vault server)))
    (unless vault (error "No vault."))
    (when (member op '(:approve :deny))
      (unless (eq t (decide-vault-request server nil (first args) (if (eq op :approve) 1 3)))
        (error "Stale request."))
      (return-from vault-administration "ok"))
    (sb-thread:with-mutex ((vault-lock vault))
      (ecase op
        (:requests (loop for (ticket id name) in (vault-pending vault)
                         collect (format nil "~A :~D read ~A" ticket id name)))
        (:audit (loop for (time role id action name result) in (vault-history vault)
                      collect (format nil "~D ~A :~D ~(~A~) ~A ~(~A~)" time role id action name result)))
        ((:grant :revoke)
         (destructuring-bind (name target &optional duration) args
           (let* ((panes (loop for (nil . p) in (all-panes server)
                               when (or (equal target (pane-secret-role p))
                                        (equal target (format nil ":~D" (pane-id p))))
                                 collect p)))
             (unless (= 1 (length panes)) (error "Unknown or ambiguous pane."))
             (vault-entry vault name)
             (change-grant vault (first panes) name
                           (if (eq op :revoke) :revoked
                               (cond ((or (not duration) (equal duration "once")) :once)
                                     ((equal duration "15m") :15m)
                                     ((equal duration "pane") :pane)))))))))))
