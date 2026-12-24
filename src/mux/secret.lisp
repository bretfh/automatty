;;;; On-demand access. The secret goes over a private pipe or the broker socket.
(in-package #:atty)

(defun secret-input (&optional (prompt "Value: "))
  "Read one value without putting it in argv or echoing it to the pane."
  (let* ((fd tty:+stdin+) (interactive (tty:terminal-p fd))
         (saved (when interactive (sb-posix:tcgetattr fd))))
    (unwind-protect
         (if saved
             (let ((mode (sb-posix:tcgetattr fd)))
               (setf (sb-posix:termios-lflag mode)
                     (logandc2 (sb-posix:termios-lflag mode) (logior sb-posix:echo sb-posix:echonl)))
               (sb-posix:tcsetattr fd sb-posix:tcsaflush mode)
               (write-string prompt *error-output*)
               (finish-output *error-output*)
               (valid-secret-line (read-line *standard-input* nil nil)))
             (let ((buf (make-array 65538 :element-type '(unsigned-byte 8))))
               (unwind-protect
                    (with-open-stream (input (sb-sys:make-fd-stream (sb-posix:dup fd)
                                                                    :input t :element-type '(unsigned-byte 8)))
                      (let ((n (read-sequence buf input)))
                        (when (and (plusp n) (= 10 (aref buf (1- n)))) (decf n))
                        (valid-secret-line (sb-ext:octets-to-string buf :end n :external-format :utf-8))))
                 (fill buf 0))))
      (when saved
        (sb-posix:tcsetattr fd sb-posix:tcsaflush saved)
        (terpri *error-output*)))))

(defun secret-value-from (tail)
  (if (not tail) (secret-input)
      (let ((p (sb-ext:run-program (second tail) (cddr tail) :search t :wait nil
                                   :input nil :output :stream :error t)))
        (unwind-protect (read-vault-output p) (sb-ext:process-close p)))))

(defun standalone-secret (op name tail)
  "Outside a pane, the local user can operate on a KDBX directly."
  (let* ((db (sb-ext:posix-getenv "ATTY_KEEPASS_DB"))
         (key (sb-ext:posix-getenv "ATTY_KEEPASS_KEY_FILE")))
    (unless (and db (uiop:absolute-pathname-p db) (or (null key) (uiop:absolute-pathname-p key)))
      (error "Use a declared pane or set an absolute ATTY_KEEPASS_DB path."))
    (unless (or key (tty:terminal-p tty:+stdin+))
      (error "Use an interactive terminal to unlock this database."))
    (let ((vault (make-instance 'keepass-vault :database db :key-file key :entries nil)))
      (case op
        (:get (retrieve-secret vault name))
        (:remove (remove-secret vault name))
        ((:add :update)
         (if key
             (store-secret vault name (secret-value-from tail) :update (eq op :update))
             (progn
               (when tail (error "A producer needs a broker or key-file vault."))
               (let ((p (sb-ext:run-program "keepassxc-cli"
                                           (list (if (eq op :add) "add" "edit") "-p" db (absolute-entry name))
                                           :search t :input t :output t :error t :wait nil)))
                 (unwind-protect
                      (unless (zerop (vault-status p)) (error "KeePassXC could not save this entry."))
                   (sb-ext:process-close p))))))
        (t (error "This action needs a configured server."))))))

(defun ask-vault (path form)
  (let ((reply
          (first (if (eq (first form) :secret-admin)
                     (request path (list form) :patience 30)
                     (call-with-wire
                      path
                      (lambda (wire)
                        (wire-send-text wire (format nil "~A~%~A~%~A"
                                                     (first form) (or (second form) "")
                                                     (or (third form) "")))
                        (wire-request wire nil (constantly t) 30)))))))
    (unless reply (error "Secret broker unavailable."))
    (when (eq (first reply) :locked)
      (error "KeePass is locked. Ask the owner to run atty secret unlock from a control terminal."))
    (unless (eq (first reply) :ok) (error "Secret request denied or entry unavailable."))
    (second reply)))

(defun secret-command (args)
  (let* ((op (find (first args) '(:list :add :update :remove :get :request :requests :lock :unlock :status
                                   :grant :revoke :approve :deny :audit) :test #'string-equal))
         (name (second args)) (tail (cddr args))
         ;; A shell handed off by an older server already has ATTY_SOCKET.
         (inside (sb-ext:posix-getenv "ATTY_SOCKET"))
         (portal (if (and inside (plusp (length inside))) (vault-path-for inside)
                     (sb-ext:posix-getenv "ATTY_SECRET_SOCKET")))
         (admin (or (and (eq op :status) (or *server-name* (zerop (length portal))))
                    (member op '(:lock :requests :grant :revoke :audit :approve :deny)))))
    (unless (case op
              ((:list :requests :audit :lock :status) (null (rest args)))
              (:unlock (and (null tail)
                            (or (null name) (and (uiop:absolute-pathname-p name)
                                                 (not (find #\Newline name))))))
              ((:approve :deny :remove :request) (and (secret-name-p name) (null tail)))
              (:grant (and (secret-name-p name) (member (length tail) '(1 2))))
              (:revoke (and (secret-name-p name) (= 1 (length tail))))
              (:get (and (secret-name-p name) (or (null tail) (equal tail '("--reveal")))))
              ((:add :update) (and (secret-name-p name)
                                   (or (null tail) (and (equal (first tail) "--") (second tail))))))
      (error "See atty help secret for usage."))
    (when (and (eq op :get) (tty:terminal-p tty:+stdout+) (null tail))
      (error "Pipe the value to a consumer. --reveal permits terminal output, which a managed pane masks."))
    (let ((result
            (cond ((eq op :unlock)
                   (when (and portal (plusp (length portal)))
                     (error "Unlock from the owner's control terminal."))
                   (let ((password (secret-input "KeePass password: ")))
                     (unwind-protect
                          (ask-vault (vault-path-for (server-socket-path))
                                     (list :unlock name password))
                       (fill password #\Null))))
                  (admin (ask-vault (server-socket-path) (list :secret-admin op (rest args))))
                  (*server-name* (error "Make this request in the consuming pane."))
                  ((and portal (plusp (length portal)))
                   (ask-vault portal (list op name (when (member op '(:add :update))
                                                    (secret-value-from tail)))))
                  (t (standalone-secret op name tail)))))
      (case op
        ((:get :request :status) (write-line result))
        ((:list :requests :audit) (dolist (item result) (write-line item))))
      0)))
