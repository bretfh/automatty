(in-package #:atty/protocol)

(defun monotonic-ns ()
  ;; the internal real time is monotonic on every platform sbcl runs on, and
  ;; sb-unix names its clocks differently on each: this asks nothing of them
  (* (get-internal-real-time)
     #.(floor 1000000000 internal-time-units-per-second)))

(declaim (ftype (function () integer) now-ms))
(defun now-ms () (floor (monotonic-ns) 1000000))

(defun config-dir ()
  "Where somebody's own files are: $XDG_CONFIG_HOME/atty/, or ~/.config/atty/."
  (let ((config (sb-ext:posix-getenv "XDG_CONFIG_HOME")))
    (merge-pathnames "atty/"
                     (if (and config (plusp (length config)))
                         (concatenate 'string (string-right-trim "/" config) "/")
                         (merge-pathnames ".config/" (user-homedir-pathname))))))

(defun default-shell ()
  (or (sb-ext:posix-getenv "SHELL") "/bin/sh"))

(defun cwd ()
  (ignore-errors (sb-posix:getcwd)))

(defun socket-directory ()
  "Where the sockets live, made if it is not there and shut to everybody else.

A socket in it is a way to type into somebody's shell, so who may open the
directory is the whole of the access control there is: the sockets themselves
carry no idea of who is asking."
  (let* ((run (sb-ext:posix-getenv "XDG_RUNTIME_DIR"))
         (dir (ensure-directories-exist
               (pathname (if (and run (plusp (length run)))
                             (format nil "~A/atty/" (string-right-trim "/" run))
                             (format nil "/tmp/atty-~D/" (sb-posix:getuid)))))))
    (ignore-errors (sb-posix:chmod (namestring dir) #o700))
    dir))

(defvar *server-name* nil
  "Which server, when -L said. One server holds every session, the way tmux's
does; a second one is for somebody who asks for it by name.")

(defun server-file-name (said what)
  "SAID as a file name in the socket directory. A name with a directory in it
would put the socket somewhere nobody is looking for it and under permissions
nobody set."
  (let ((name (file-namestring (princ-to-string said))))
    (when (zerop (length name))
      (error "~S is not a name ~A can have" said what))
    name))

(defun server-name ()
  (let ((env (sb-ext:posix-getenv "ATTY_SERVER")))
    (or *server-name* (and env (plusp (length env)) env) "default")))

(defun socket-path (&optional (name (server-name)))
  "Where the socket for the server called NAME is."
  (namestring (merge-pathnames (server-file-name name "a server") (socket-directory))))

(defun server-socket-path ()
  "The server this invocation talks to: the one -L or ATTY_SERVER names, else
the one the pane it is running in belongs to, else the user's own."
  (let ((inside (sb-ext:posix-getenv "ATTY_SOCKET")))
    (if (and (null *server-name*)
             (null (sb-ext:posix-getenv "ATTY_SERVER"))
             inside (plusp (length inside)))
        inside
        (socket-path))))

(defun wire-request (wire forms done patience)
  "One exchange on a connected wire. Do not reuse it after a timeout."
  (let ((received nil))
    (dolist (form forms) (wire-send wire form))
    (loop with deadline = (+ (get-internal-real-time) (* 10 internal-time-units-per-second))
          until (wire-flush wire)
          do (when (or (not (wire-open wire)) (> (get-internal-real-time) deadline))
               (return-from wire-request nil))
             (sb-unix:unix-simple-poll (wire-fd wire) :output 100))
    (loop with deadline = (+ (get-internal-real-time) (* patience internal-time-units-per-second))
          until (> (get-internal-real-time) deadline)
          do (when (sb-unix:unix-simple-poll (wire-fd wire) :input 100)
               (unless (wire-receive wire) (return))
               (loop for form = (wire-read-message wire)
                     while form
                     do (push form received)
                        (when (funcall done form)
                          (return-from wire-request (nreverse received))))))
    (nreverse received)))

(defun connect-wire (path)
  "Open an attachment. Its owner must call WIRE-CLOSE when it leaves."
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream))
        (wire nil))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-connect socket path)
           (setf wire (make-wire (sb-bsd-sockets:socket-file-descriptor socket) socket)))
      (unless wire (sb-bsd-sockets:socket-close socket)))))

(defun call-with-wire (path function)
  (let ((wire (connect-wire path)))
    (unwind-protect (funcall function wire) (wire-close wire))))

(defun request (path forms &key (patience 3) (done (constantly t)))
  "Gather replies on a dedicated connection until DONE or a timeout."
  (handler-case (call-with-wire path (lambda (wire) (wire-request wire forms done patience)))
    (error () nil)))

(defun socket-present-p (path)
  ;; A daemon can unlink its socket between the initial stat and truename
  ;; inside PROBE-FILE, particularly while waiting for a restart.
  (handler-case (probe-file path) (file-error () nil)))

(defun probe-socket (path &optional (patience 3))
  "What a server at PATH says when knocked on, or nil when nothing answers.

Something listening is not the same as a server: one wedged on its way out
still holds its socket, so a connection to it succeeds and then nothing ever
comes back, and a client that took that for a living server would sit at a
screen that never arrives."
  (and (socket-present-p path)
       (handler-case
           (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
             (sb-bsd-sockets:socket-connect socket path)
             (let ((wire (make-wire (sb-bsd-sockets:socket-file-descriptor socket)
                                    socket))
                   (deadline (+ (get-internal-real-time)
                                (* patience internal-time-units-per-second)))
                   (here nil))
               (unwind-protect
                    (progn
                      (wire-send wire '(:knock))
                      (wire-flush wire)
                      (loop until here
                            do (when (> (get-internal-real-time) deadline) (return))
                               (when (sb-unix:unix-simple-poll (wire-fd wire) :input 100)
                                 (unless (wire-receive wire) (return))
                                 (loop for form = (wire-read-message wire)
                                       while form
                                       do (when (and (consp form)
                                                     (eq :here (first form)))
                                            (setf here form))))))
                 (wire-close wire))
               here))
         (error () nil))))

(defun server-alive-p (path &optional (patience 3))
  (and (probe-socket path patience) t))

(defun inventory-paths ()
  (sort (remove-if-not
         (lambda (path)
           (ignore-errors
             (sb-posix:s-issock (sb-posix:stat-mode (sb-posix:lstat (namestring path))))))
         (directory (merge-pathnames "*" (socket-directory)) :resolve-symlinks nil))
        #'string< :key #'file-namestring))

(defstruct endpoint name path host remote process worker
  (due 0) seen panes version invalidated (status :checking) paused)

(defun stop-forward (link)
  (let ((p (shiftf (endpoint-process link) nil)))
    (when p
      (when (sb-ext:process-alive-p p) (sb-ext:process-kill p 15))
      (sb-ext:process-wait p)
      (sb-ext:process-close p))
    ;; SSH leaves its socket behind. Only touch the private forwarding directory.
    (when (and (endpoint-host link) (endpoint-path link))
      (ignore-errors (delete-file (endpoint-path link))))))

(defun start-forward (link)
  (stop-forward link)
  (setf (endpoint-process link)
        (sb-ext:run-program
         "ssh" (list "-NT" "-S" "none" "-o" "BatchMode=yes" "-o" "ExitOnForwardFailure=yes"
                     "-o" "ConnectTimeout=5" "-o" "ServerAliveInterval=10"
                     "-o" "ServerAliveCountMax=2" "-L"
                     (format nil "~A:~A" (endpoint-path link) (endpoint-remote link))
                     "--" (endpoint-host link))
         :search t :wait nil :input nil :output nil :error nil)))

(defun endpoint-arguments (file)
  "A list of endpoint declarations, read as data. No shell or init evaluation."
  (with-open-file (in file :external-format :utf-8)
    (with-standard-io-syntax
      (let* ((*read-eval* nil)
             (specs (read in)))
        (unless (eq :eof (read in nil :eof)) (error "Expected one list in ~A" file))
        (loop for spec in specs
              unless (and (consp spec)
                          (case (car spec) (:ssh (= 4 (length spec))) (:socket (= 3 (length spec))))
                          (every #'stringp (cdr spec)))
                do (error "Invalid endpoint in ~A" file)
              append (cons (if (eq (car spec) :ssh) "--ssh" "--socket") (cdr spec)))))))

(defun server-endpoints (args)
  (let ((links nil))
    (labels ((add (name path &optional host remote)
               (when (or (zerop (length name)) (find name links :key #'endpoint-name :test #'equal))
                 (error "Empty or duplicate server name ~S" name))
               (push (make-endpoint :name name :path path :host host :remote remote) links)))
      (dolist (path (inventory-paths)) (add (file-namestring path) (namestring path)))
      (loop while args for flag = (pop args)
            for name = (pop args) for target = (unless (equal flag "--file") (pop args))
            do (cond
                 ((and name (equal flag "--file"))
                  (setf args (append (endpoint-arguments name) args)))
                 ((and target (equal flag "--socket") (eql 0 (position #\/ target)))
                  (add name target))
                 ((and target (equal flag "--ssh") (plusp (length target))
                       (not (char= #\- (char target 0)))
                       (first args) (eql 0 (position #\/ (first args)))
                       (not (find #\: (first args))))
                  (add name nil target (pop args)))
                 (t (error "Use --socket NAME /path or --ssh NAME HOST /remote/path")))))
    (nreverse links)))

(defun fetch-endpoint (path)
  (find :panes (request path '((:panes)) :patience 2
                         :done (lambda (f) (eq :panes (first f)))) :key #'first))

(defun endpoint-ready-p (link)
  (and (eq :online (endpoint-status link)) (not (endpoint-paused link))
       (< (- (now-ms) (endpoint-seen link)) 4000)))

(defun refresh-endpoints (links)
  ;; Each completed request becomes visible independently. A slow remote
  ;; never holds a snapshot of another server behind its deadline.
  (let ((now (now-ms)))
    (dolist (link links)
      (let ((thread (endpoint-worker link)))
        (when (and thread (not (sb-thread:thread-alive-p thread)))
          (let ((reply (ignore-errors (sb-thread:join-thread thread))))
            (setf (endpoint-worker link) nil)
            (unless (or (shiftf (endpoint-invalidated link) nil) (endpoint-paused link))
              (setf (endpoint-due link) (+ now (if reply 1000 2000))
                    (endpoint-status link) (if reply :online :offline))
              (when reply
                (setf (endpoint-panes link) (second reply)
                      (endpoint-version link) (fourth reply) (endpoint-seen link) now)))))))
    (loop with room = (- 4 (count-if #'endpoint-worker links))
          for link in (sort (copy-list links) #'< :key #'endpoint-due)
          while (plusp room)
          when (and (not (endpoint-paused link)) (not (endpoint-worker link))
                    (<= (endpoint-due link) now))
          do (let ((path (endpoint-path link)))
               (cond ((and (endpoint-host link)
                           (not (and (endpoint-process link)
                                     (sb-ext:process-alive-p (endpoint-process link)))))
                      (setf (endpoint-due link) (+ now 3000)
                            (endpoint-status link) :offline)
                      (when (ignore-errors (start-forward link))
                        (setf (endpoint-due link) (+ now 400)
                              (endpoint-status link) :connecting)))
                     (t (decf room)
                        (setf (endpoint-worker link)
                              (sb-thread:make-thread (lambda () (fetch-endpoint path))
                                                     :name "atty server status"))))))))

(defun server-rows (links)
  (loop for link in links append
        (loop for pane in (or (endpoint-panes link) '(nil))
              collect (list link pane))))

(defun server-row-key (row)
  (let ((pane (second row)))
    (list (endpoint-name (first row)) (getf pane :generation) (getf pane :session) (getf pane :id))))

(defun attention-rows (rows)
  (stable-sort (loop for row in rows
                     when (and (endpoint-ready-p (first row))
                               (eq :blocked (getf (second row) :state)))
                       collect row)
               #'> :key (lambda (row) (or (getf (second row) :for) 0))))
