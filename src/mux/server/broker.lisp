;;;; One restricted Unix socket. Only the session leader assigned by the PTY
;;;; launcher identifies a pane. The client supplies neither a role nor a PID.
(in-package #:atty)

(defun retire-server-vault (server)
  (loop for vault = (server-vault server) while vault do
    (sb-thread:with-mutex ((vault-lock vault))
      (when (eq vault (server-vault server))
        (setf (server-vault server) nil
              (vault-pending vault) nil)
        (clrhash (vault-grants vault))
        (forget-password vault)))))

(defun install-server-vault (server)
  ;; Keep one authoritative policy per server. A failed init must not silently
  ;; replace a declared policy with a permissive default.
  (unless *init-error*
    (let ((declared (getf (cddr (declared-for server)) :vault)))
      (when declared (setf (server-vault-database server) nil))
      (setf (server-vault server)
            (cond (declared declared)
                  ((server-vault-database server)
                   (make-instance 'keepass-vault :database (server-vault-database server) :ad-hoc t))
                  (t (make-instance 'memory-vault :ad-hoc t)))))
    (handler-case (ensure-vault-socket server)
      (error (e)
        (retire-server-vault server)
        (push (list (format nil "Secret broker unavailable: ~A" e) :warning)
              (server-notes server))))))

(defun declare-vault-roles (vault sessions)
  (when (and vault (not (typep vault 'secret-vault))) (error "Invalid vault."))
  (labels ((walk (node)
             (if (eq (car node) :pane)
                 (let* ((options (cddr node)) (rules (getf options :secrets))
                        (name (getf options :name)))
                   (when rules
                     (unless (and vault (secret-name-p name) (not (gethash name (vault-roles vault))))
                       (error "A scoped pane needs a server vault and a unique, stable name."))
                     (dolist (rule rules)
                       (destructuring-bind (action pattern) rule
                         (unless (and (member action '(:read :write :remove :request))
                                      (stringp pattern)
                                      (or (secret-name-p pattern)
                                          (and (uiop:string-suffix-p pattern "/*")
                                               (secret-name-p (subseq pattern 0 (- (length pattern) 2))))))
                           (error "Invalid secret rule for ~A" name))))
                     (setf (gethash name (vault-roles vault))
                           (make-instance 'access-policy :command (second node) :rules rules))))
                 (mapc #'walk (getf (rest node) :parts)))))
    (dolist (session sessions)
      (dolist (window (getf (cddr session) :windows))
        (walk (getf (cddr window) :layout))))))

(defun vault-route (vault pane)
  (let ((role (gethash (pane-secret-role pane) (vault-roles vault))))
    (and role (or (null (policy-command role))
                  (equal (policy-command role) (pane-command pane))) role)))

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
  ;; The broker endpoint accepts no Lisp reader syntax, symbols or forms.
  (let* ((first (position #\Newline text))
         (second (and first (position #\Newline text :start (1+ first))))
         (op (and first (find (subseq text 0 first)
                              '(:list :status :get :add :update :remove :request :unlock) :test #'string-equal))))
    (unless (and op second) (error "Invalid secret request."))
    (list op (unless (member op '(:list :status)) (subseq text (1+ first) second))
          (when (member op '(:add :update :unlock)) (subseq text (1+ second))))))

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

(defgeneric permits-p (policy action name)
  (:documentation "Does this policy permit ACTION for the exact public NAME?"))

(defmethod permits-p ((policy access-policy) action name)
  (loop for (verb pattern) in (policy-rules policy)
        thereis (and (eq action verb)
                     (if (uiop:string-suffix-p pattern "/*")
                         (uiop:string-prefix-p (subseq pattern 0 (1- (length pattern))) name)
                         (equal name pattern)))))

(defun pane-identity (pane)
  (cons (pane-id pane) (pane-pid pane)))

(defun secret-rule-p (vault pane action name)
  (let ((policy (vault-route vault pane))
        (ref (gethash name (vault-references vault))))
    (cond (policy (permits-p policy action name))
          ;; A removed or changed declaration must not inherit ad hoc rights.
          ((pane-secret-role pane) nil)
          ((ad-hoc-p vault)
           (or (and (eq action :request) (or ref (typep vault 'keepass-vault)))
               (and ref (equal (reference-owner ref) (pane-identity pane)))))
          (t nil))))

(defun vault-audit (vault pane action name decision)
  (push (list (get-universal-time) (or (pane-secret-role pane) "pane") (pane-id pane) action name decision)
        (vault-history vault))
  (let ((last (nthcdr 127 (vault-history vault)))) (when last (setf (cdr last) nil))))

(defun grant-key (pane name) (list (pane-id pane) (pane-pid pane) name))

(defun read-permit (vault pane name)
  (let ((grant (gethash (grant-key pane name) (vault-grants vault))))
    (cond ((null grant) (when (secret-rule-p vault pane :read name) :declared))
          ((eq (grant-scope grant) :revoked) nil)
          ((or (not (grant-until grant)) (> (grant-until grant) (now-ms))) (grant-scope grant)))))

(defun vault-question (vault pane)
  (find (pane-id pane) (vault-pending vault) :key #'request-pane-id))

(defun change-grant (vault pane name duration)
  (unless (and (member duration '(:once :pane :revoked :15m))
               (or (secret-rule-p vault pane :request name)
                   (secret-rule-p vault pane :read name)
                   ;; An operator can explicitly target an undeclared pane.
                   (and (null (pane-secret-role pane)) (not (ad-hoc-p vault)))))
    (error "Outside policy."))
  (unless (and (pane-running pane) (not (pane-ended pane))) (error "Pane closed."))
  (when (and (vault-locked-p vault) (not (eq duration :revoked))) (error "Vault locked."))
  (vault-entry vault name)
  (setf (gethash (grant-key pane name) (vault-grants vault))
        (make-instance 'access-grant :scope duration
                       :until (when (eq duration :15m) (+ (now-ms) 900000)))
        (vault-pending vault)
        (remove-if (lambda (q) (and (= (request-pane-id q) (pane-id pane))
                                    (equal (request-name q) name)))
                   (vault-pending vault)))
  (vault-audit vault pane :grant name duration)
  "ok")

(defun forget-pane-access (server pane)
  (let ((vault (and server (server-vault server))))
    (when vault
      (sb-thread:with-mutex ((vault-lock vault))
        (setf (vault-pending vault)
              (remove (pane-id pane) (vault-pending vault) :key #'request-pane-id))
        (maphash (lambda (key permit)
                   (declare (ignore permit))
                   (when (= (first key) (pane-id pane)) (remhash key (vault-grants vault))))
                 (vault-grants vault))))))

(defun queue-vault-request (vault pane name)
  (unless (secret-rule-p vault pane :request name) (error "Outside policy."))
  (let ((previous (vault-question vault pane)))
    (when previous
      (if (equal name (request-name previous)) (return-from queue-vault-request (request-ticket previous))
          (error "A request is already pending."))))
  (let ((id (format nil "vault-~A-~D" (vault-epoch vault) (incf (vault-serial vault)))))
    (push (make-instance 'access-request :ticket id :pane (pane-id pane)
                         :pid (pane-pid pane) :name name :since (now-ms))
          (vault-pending vault))
    id))

(defun visible-secrets (vault pane)
  (let ((policy (vault-route vault pane))
        (names (copy-list (list-secrets vault))))
    ;; Exact rules and explicit grants are also discoverable for databases
    ;; without a fixed alias catalogue. Never walk the database.
    (when (and policy (typep vault 'keepass-vault) (not (vault-entries vault)))
      (loop for (nil pattern) in (policy-rules policy)
            when (secret-name-p pattern) do (pushnew pattern names :test #'equal)))
    (loop for (id pid name) being the hash-keys of (vault-grants vault)
          when (and (= id (pane-id pane)) (= pid (pane-pid pane)))
            do (pushnew name names :test #'equal))
    (sort (loop for name in names
                when (or (read-permit vault pane name)
                         (and policy (some (lambda (action) (permits-p policy action name))
                                           '(:request :write :remove))))
                  collect name) #'string<)))

(defun vault-operation (vault pane op name value)
  (when (and (pane-secret-role pane) (not (vault-route vault pane))) (error "Role changed."))
  (when (eq op :list) (return-from vault-operation (visible-secrets vault pane)))
  (when (vault-locked-p vault) (error "Vault locked."))
  (vault-entry vault name)
  (case op
    (:request (queue-vault-request vault pane name))
    (:get
     (let ((permit (read-permit vault pane name)))
       (unless permit (error "Read denied."))
       (let ((value (retrieve-secret vault name)))
         (guard-issued-value pane name value)
         (when (eq permit :once)
           (setf (gethash (grant-key pane name) (vault-grants vault))
                 (make-instance 'access-grant :scope :revoked)))
         value)))
    ((:add :update)
     (unless (or (secret-rule-p vault pane :write name)
                 (and (ad-hoc-p vault) (eq op :add) (not (pane-secret-role pane))))
       (error "Write denied."))
     (store-secret vault name (valid-secret-line value) :update (eq op :update))
     (guard-issued-value pane name value)
     (unless (vault-entries vault)
       (setf (gethash name (vault-references vault))
             (make-instance 'secret-reference :name name :path name
                            :owner (and (ad-hoc-p vault) (pane-identity pane)))))
     "ok")
    (:remove
     (unless (secret-rule-p vault pane :remove name) (error "Remove denied."))
     (remove-secret vault name)
     (unless (vault-entries vault) (remhash name (vault-references vault)))
     (setf (vault-pending vault) (remove name (vault-pending vault) :key #'request-name :test #'equal))
     (maphash (lambda (key permit)
                (declare (ignore permit))
                (when (equal name (third key))
                  (remhash key (vault-grants vault))))
              (vault-grants vault))
     "ok")
    (t (error "Unknown operation."))))

(defun vault-notify (server)
  (dolist (w (all-watchers server))
    (when (watcher-session w) (draw-again w))))

(defun unlock-server-vault (server vault database password)
  ;; An operator can attach a database to a fresh, undeclared server. Never
  ;; change an init policy or silently abandon live memory entries.
  (if (and (plusp (length database))
           (not (and (typep vault 'keepass-vault) (equal database (vault-database vault)))))
      (let ((new (make-instance 'keepass-vault :database database :ad-hoc t)))
        (unless (and (uiop:absolute-pathname-p database) (ad-hoc-p vault)
                     (typep vault 'memory-vault) (not (list-secrets vault))
                     (not (vault-pending vault)) (zerop (hash-table-count (vault-grants vault))))
          (error "Vault already configured."))
        (unlock-keepass new password)
        (setf (server-vault-database server) database
              (server-vault server) new))
      (progn
        (unless (vault-locked-p vault) (error "No locked database."))
        (unlock-keepass vault password)))
  "ok")

(defun lock-server-vault (vault)
  (unless (and (typep vault 'keepass-vault) (not (vault-key-file vault)))
    (error "Lock requires a password-protected database."))
  (forget-password vault)
  (setf (vault-pending vault) nil)
  ;; Keep revocations effective across a lock/unlock cycle.
  (maphash (lambda (key grant)
             (declare (ignore grant))
             (setf (gethash key (vault-grants vault))
                   (make-instance 'access-grant :scope :revoked)))
           (vault-grants vault))
  "ok")

(defun vault-description (vault)
  (typecase vault
    (keepass-vault (cond ((vault-key-file vault) "KeePass · key file")
                         ((vault-locked-p vault) "KeePass · locked")
                         (t "KeePass · unlocked")))
    (memory-vault "Memory · temporary")
    (t "Configured provider")))

(defun vault-message (server watcher form)
  ;; Credentials use only the bounded broker parser, never the general command
  ;; reader, which can echo malformed forms into diagnostic output.
  (let* ((vault (server-vault server)) (peer (watcher-secret-peer watcher))
         (pane (and peer (peer-pane server peer))))
    (destructuring-bind (op name value) form
      (unwind-protect
           (send-message
            watcher
            (handler-case
                (progn
                  (unless (and vault peer) (error "Denied."))
                  (sb-thread:with-mutex ((vault-lock vault))
                    (unless (eq vault (server-vault server)) (error "Reloaded."))
                    (cond
                      ((eq op :unlock)
                       (when pane (error "Denied."))
                       (list :ok (unlock-server-vault server vault name value)))
                      ((not (and pane (pane-running pane) (not (pane-ended pane))
                                 (or (member op '(:list :status)) (secret-name-p name))))
                       '(:denied))
                      ((eq op :status) (list :ok (vault-description vault)))
                      ((and (vault-locked-p vault) (not (eq op :list)))
                       (vault-audit vault pane op name :locked)
                       '(:locked))
                      (t
                       (handler-case
                           (let ((result (vault-operation vault pane op name value)))
                             (vault-audit vault pane op name :ok)
                             (list :ok result))
                         (error ()
                           (vault-audit vault pane op name :denied)
                           '(:denied)))))))
              (error () '(:denied))))
        (when (and value (eq op :unlock)) (fill value #\Null)))
      (when (member op '(:request :add :get :remove :unlock)) (vault-notify server)))
    t))

(defun mark-exposure (pane row now vault)
  (let ((incident (pane-incident pane)))
    (when incident
      (destructuring-bind (ticket since name) incident
        (setf (getf row :known) t (getf row :state) :blocked
              (getf row :state-source) :vault (getf row :question-id) ticket
              (getf row :can-review) t (getf row :for) (max 0 (- now since))
              (getf row :asks)
              (list :subject (if name (format nil "Masked secret ~A" name) "Masked possible credential")
                    :detail '("Found in terminal output. Check the source and rotate if needed.")
                    :options (if (and vault name (read-permit vault pane name))
                                 '((1 "Dismiss") (2 "Revoke pane read access"))
                                 '((1 "Dismiss")))))))))

(defun decide-exposure (server pane-id ticket choice)
  ;; Never turn a stale exposure into a keypress or a grant decision.
  (let* ((pane (and pane-id (cdr (find pane-id (all-panes server)
                                       :key (lambda (pair) (pane-id (cdr pair)))))))
         (incident (and pane (pane-incident pane)))
         (name (third incident))
         (vault (server-vault server)))
    (unless (and incident (equal ticket (first incident)))
      (return-from decide-exposure :stale))
    (case choice
      (1 nil)
      (2 (unless (and name vault) (return-from decide-exposure :no-such-option))
         (sb-thread:with-mutex ((vault-lock vault))
           (unless (and (eq incident (pane-incident pane)) (eq vault (server-vault server))
                        (read-permit vault pane name)
                        (ignore-errors (change-grant vault pane name :revoked) t))
             (return-from decide-exposure :stale))))
      (otherwise (return-from decide-exposure :no-such-option)))
    (unless (eq incident (sb-ext:compare-and-swap (pane-incident pane) incident nil))
      (return-from decide-exposure :stale))
    (vault-notify server)
    t))

(defun mark-vault-requests (server rows now)
  "Use the same pending decision in Review, the board and server inventories.
Keep the pane's program identity. Its own prompt is visible again after review."
  (let ((vault (server-vault server)))
    (dolist (q (and vault (vault-pending vault)))
      (let ((row (find (request-pane-id q) rows :key (lambda (r) (getf r :id)))))
        (when row
          (setf (getf row :known) t (getf row :state) :blocked
                (getf row :state-source) :vault (getf row :question-id) (request-ticket q)
                (getf row :can-review) t (getf row :for) (max 0 (- now (request-since q)))
                (getf row :asks)
                (list :subject (format nil "Read secret ~A?" (request-name q))
                      :detail (list (format nil "All processes in pane :~D share this access." (request-pane-id q)))
                      :options '((1 "Allow once") (2 "Allow 15 minutes") (3 "Deny")))))))))

(defun vault-control-client-p (server watcher)
  (let ((peer (and watcher (watcher-socket watcher) (peer-session (watcher-socket watcher)))))
    (and peer (not (peer-pane server peer)))))

(defun vault-question-id (expected)
  (let ((id (if (consp expected) (third expected) expected)))
    (and (stringp id) (uiop:string-prefix-p "vault-" id) id)))

(defun decide-vault-request (server pane-id ticket choice)
  (when (and (stringp ticket) (uiop:string-prefix-p "vault-leak-" ticket))
    (return-from decide-vault-request (decide-exposure server pane-id ticket choice)))
  (let ((vault (server-vault server)))
    (unless vault (return-from decide-vault-request :stale))
    (sb-thread:with-mutex ((vault-lock vault))
      (let* ((q (find ticket (vault-pending vault) :key #'request-ticket :test #'equal))
             (pane (and q (cdr (find (request-pane-id q) (all-panes server)
                                     :key (lambda (p) (pane-id (cdr p))))))))
        (unless (and pane (or (null pane-id) (= pane-id (request-pane-id q)))
                     (= (pane-pid pane) (request-pid q)) (pane-running pane) (not (pane-ended pane))
                     (eq vault (server-vault server)))
          (return-from decide-vault-request :stale))
        (case choice
          ((1 2) (change-grant vault pane (request-name q) (if (= choice 1) :once :15m)))
          (3 (setf (vault-pending vault) (remove q (vault-pending vault)))
             (vault-audit vault pane :request (request-name q) :denied))
          (t (return-from decide-vault-request :no-such-option)))))
    (vault-notify server)
    t))

(defun pane-access-lines (server pane)
  "Inspector metadata only. Don't wait for a running database operation."
  (let ((vault (server-vault server)))
    (when vault
      (sb-thread:with-mutex ((vault-lock vault) :wait-p nil)
        (let* ((policy (vault-route vault pane))
               (lines (when policy
                        (loop for (action pattern) in (policy-rules policy)
                              collect (format nil "~:(~A~)  ~A" action pattern)))))
          (when (ad-hoc-p vault)
            (maphash (lambda (name ref)
                       (when (equal (reference-owner ref) (pane-identity pane))
                         (push (format nil "Owner  ~A" name) lines)))
                     (vault-references vault)))
          (maphash (lambda (key grant)
                     (when (and (= (first key) (pane-id pane)) (= (second key) (pane-pid pane)))
                       (let ((label (case (grant-scope grant)
                                      (:once "One read")
                                      (:pane "Until pane closes")
                                      (:revoked "Read revoked")
                                      (:15m (let ((ms (- (grant-until grant) (now-ms))))
                                              (if (plusp ms)
                                                  (format nil "~D min left" (ceiling ms 60000))
                                                  "Read expired"))))))
                         (push (format nil "~A  ~A" label (third key)) lines))))
                   (vault-grants vault))
          (when (and lines (vault-locked-p vault)) (push "KeePass locked" lines))
          lines)))))

(defun vault-administration (server op args)
  (let ((vault (server-vault server)))
    (unless vault (error "No vault."))
    (when (member op '(:approve :deny))
      (unless (eq t (decide-vault-request server nil (first args) (if (eq op :approve) 1 3)))
        (error "Stale request."))
      (return-from vault-administration "ok"))
    (sb-thread:with-mutex ((vault-lock vault))
      (unless (eq vault (server-vault server)) (error "Reloaded."))
      (ecase op
        (:status (vault-description vault))
        (:lock (lock-server-vault vault))
        (:requests (loop for q in (vault-pending vault)
                         collect (format nil "~A :~D read ~A" (request-ticket q)
                                         (request-pane-id q) (request-name q))))
        (:audit (loop for (time role id action name result) in (vault-history vault)
                      collect (format nil "~D ~A :~D ~(~A~) ~A ~(~A~)" time role id action name result)))
        ((:grant :revoke)
         (destructuring-bind (name target &optional duration) args
           (let* ((panes (loop for (nil . p) in (all-panes server)
                               when (or (equal target (or (pane-secret-role p) (pane-name p)))
                                        (equal target (format nil ":~D" (pane-id p))))
                                 collect p)))
             (unless (= 1 (length panes)) (error "Unknown or ambiguous pane."))
             (vault-entry vault name)
             (change-grant vault (first panes) name
                           (if (eq op :revoke) :revoked
                               (cond ((or (not duration) (equal duration "once")) :once)
                                     ((equal duration "15m") :15m)
                                     ((equal duration "pane") :pane)))))))))))
